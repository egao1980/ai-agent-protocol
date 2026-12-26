(in-package #:ai-agent-protocol)

;;; Content guardrails (0.28.0, #61; cl-stack agent-policy.md, D14). Detectors
;;; say what a text holds; a policy-protocol policy says what to do about it.
;;;
;;; Four check points, each the action of one policy request:
;;;   input           a user or peer turn, before the model or a summary sees it
;;;   output          a model reply, before it enters history
;;;   tool-arguments  the arguments of a call, before the permission rules
;;;   tool-output     a tool result (or its error text), before it enters history
;;; The resource is the tool's name, "*" for input and output. The context facts
;;; are (flag CATEGORY) and (flag CATEGORY KIND) for each finding.
;;;
;;; permit accepts, permit with the obligation (redact) or (redact CATEGORY...)
;;; accepts the text without those findings. ask and forbid signal
;;; AGENT-CONTENT-FLAGGED with restarts; unhandled, the text is refused: input and
;;; output fail the run with AGENT-CONTENT-REFUSED, a refused call is denied, a
;;; refused result is withheld. A text without findings is not asked about.
;;;
;;; Journals hold what the model and the tools said. A replay checks it again.

(defstruct (content-finding (:constructor make-content-finding (category kind start end)))
  "What a detector found: KIND (\"aws-key\") of CATEGORY (\"secret\") at START to END
of the text."
  category kind start end)

(defgeneric detect-content (detector point text)
  (:documentation "→ the CONTENT-FINDINGs of DETECTOR in TEXT, checked at POINT
(:INPUT, :OUTPUT, :TOOL-ARGUMENTS or :TOOL-OUTPUT). A function is a detector:
(lambda (point text)).")
  (:method ((detector function) point text)
    (funcall detector point text)))

(defun %luhn-p (text)
  "T when the digits of TEXT pass the check of card numbers."
  (loop with sum = 0
        for digit in (nreverse (loop for c across text
                                     when (digit-char-p c) collect it))
        for double = nil then (not double)
        for value = (if double (* 2 digit) digit)
        do (incf sum (if (> value 9) (- value 9) value))
        finally (return (zerop (mod sum 10)))))

(defparameter *content-patterns*
  '(("secret" "private-key"
     "-----BEGIN [A-Z ]*PRIVATE KEY-----[\\s\\S]*?(?:-----END [A-Z ]*PRIVATE KEY-----|\\z)")
    ("secret" "aws-key" "\\b(?:AKIA|ASIA)[0-9A-Z]{16}\\b")
    ("secret" "api-key" "\\bsk-[A-Za-z0-9_-]{20,}")
    ("secret" "github-token" "\\b(?:gh[pousr]_[A-Za-z0-9]{36,}|github_pat_[A-Za-z0-9_]{22,})")
    ("secret" "slack-token" "\\bxox[abeoprs]-[A-Za-z0-9-]{10,}")
    ("pii" "email" "\\b[A-Za-z0-9._%+-]+@[A-Za-z0-9-]+(?:\\.[A-Za-z0-9-]+)+\\b")
    ("pii" "card-number" "\\b\\d(?:[ -]?\\d){12,18}\\b" %luhn-p))
  "What MAKE-REGEX-DETECTOR looks for by default: (CATEGORY KIND REGEX) and
optionally a function that says whether a match counts.")

(defclass regex-detector ()
  ((scanners :initarg :scanners :reader %detector-scanners))
  (:documentation "Finds the matches of a list of regular expressions."))

(defun make-regex-detector (&key (patterns *content-patterns*))
  "PATTERNS are like *CONTENT-PATTERNS*."
  (make-instance 'regex-detector
                 :scanners (loop for (category kind regex test) in patterns
                                 collect (list category kind
                                               (cl-ppcre:create-scanner regex) test))))

(defmethod detect-content ((detector regex-detector) point text)
  (declare (ignore point))
  (let ((findings '()))
    (loop for (category kind scanner test) in (%detector-scanners detector)
          do (cl-ppcre:do-matches (start end scanner text)
               (when (or (null test) (funcall test (subseq text start end)))
                 (push (make-content-finding category kind start end) findings))))
    (nreverse findings)))

(defvar *guardrail-policy*
  (policy:make-policy
   :name "guardrails"
   :rules '((permit :id "redact-secret-input" :action "input" :when (flag secret)
             :obligation (redact secret))
            (permit :id "redact-secret-tool-output" :action "tool-output" :when (flag secret)
             :obligation (redact secret))
            (forbid :id "no-secret-output" :action "output" :when (flag secret)
             :feedback "The reply holds a secret.")
            (forbid :id "no-secret-arguments" :action "tool-arguments" :when (flag secret)
             :feedback "Do not pass secrets to tools.")))
  "The policy of MAKE-GUARDRAILS: secrets are redacted on the way to the model and
refused on the way out. Other findings are only reported.")

(defclass guardrails ()
  ((detectors :initarg :detectors :reader guardrails-detectors)
   (policy :initarg :policy :reader guardrails-policy))
  (:documentation "The content checks of a run: settings extra :GUARDRAILS."))

(defun make-guardrails (&key (detectors (list (make-regex-detector)))
                          (policy *guardrail-policy*))
  "DETECTORS: see DETECT-CONTENT. POLICY: a policy-protocol policy, or a layered
policy whose layers can only make each other stricter."
  (make-instance 'guardrails :detectors detectors :policy policy))

;;; Conditions

(defun %findings-text (findings)
  (format nil "~{~a~^, ~}"
          (remove-duplicates
           (mapcar (lambda (f)
                     (format nil "~a (~a)" (content-finding-category f) (content-finding-kind f)))
                   findings)
           :test #'equal :from-end t)))

(define-condition agent-content-flagged (agent-condition)
  ((point :initarg :point :reader agent-content-flagged-point)
   (resource :initarg :resource :reader agent-content-flagged-resource)
   (findings :initarg :findings :reader agent-content-flagged-findings)
   (decision :initarg :decision :reader agent-content-flagged-decision))
  (:report (lambda (c s)
             (format s "~a found in the ~a~@[: ~a~]"
                     (%findings-text (agent-content-flagged-findings c))
                     (ecase (agent-content-flagged-point c)
                       (:input "input")
                       (:output "model's reply")
                       (:tool-arguments "tool arguments")
                       (:tool-output "tool output"))
                     (policy:decision-feedback (agent-content-flagged-decision c)))))
  (:documentation "The guardrail policy wants a text refused, or wants to ask. The
restarts are REDACT, CONTINUE-ANYWAY and ABORT (refuse); unhandled it is refused.
It never carries the text itself."))

(define-condition agent-content-refused (agent-content-flagged agent-error) ()
  (:documentation "A refused input or output: the error the run fails with."))

;;; Deciding

(defun redact-content (text findings)
  "TEXT with each of FINDINGS replaced by \"[redacted KIND]\"."
  (with-output-to-string (out)
    (let ((position 0))
      (dolist (f (sort (copy-list findings) #'< :key #'content-finding-start))
        (when (>= (content-finding-start f) position)
          (write-string text out :start position :end (content-finding-start f))
          (format out "[redacted ~a]" (content-finding-kind f)))
        (setf position (max position (content-finding-end f))))
      (write-string text out :start position))))

(defun %finding-facts (findings)
  (remove-duplicates
   (loop for f in findings
         collect (list "flag" (content-finding-category f))
         collect (list "flag" (content-finding-category f) (content-finding-kind f)))
   :test #'equal))

(defun %findings-to-redact (findings decision)
  "The FINDINGS the (redact CATEGORY...) obligations of DECISION name."
  (let ((obligations (policy:decision-obligations decision)))
    (if (find 1 obligations :key #'length)
        findings
        (remove-if-not (lambda (f)
                         (some (lambda (o)
                                 (member (content-finding-category f) (rest o)
                                         :test #'string-equal))
                               obligations))
                       findings))))

(defun %offer-flagged (condition)
  "Signal CONDITION with its restarts. → :REDACTED, :ACCEPTED or :REFUSED."
  (restart-case (progn (signal condition) :refused)
    (redact ()
      :report "Go on without what was found"
      :redacted)
    (continue-anyway ()
      :report "Go on with the text as it is"
      :accepted)
    (abort ()
      :report "Refuse the text"
      :refused)))

(defun %guard-text (run point text &optional (resource "*"))
  "TEXT as RUN's guardrails let it pass POINT. → (values TEXT REFUSAL), REFUSAL
being an AGENT-CONTENT-REFUSED or NIL."
  (let* ((guardrails (%extra run :guardrails))
         (findings (and guardrails (stringp text)
                        (loop for detector in (guardrails-detectors guardrails)
                              append (detect-content detector point text)))))
    (if (null findings)
        (values text nil)
        (let* ((decision (policy:evaluate-policy
                          (guardrails-policy guardrails)
                          (list :action (string-downcase point) :resources (list resource)
                                :context (%finding-facts findings))
                          :obligations '("redact")))
               (effect (or (%decision-permission-effect decision) :allow))
               (redacting (if (eq effect :allow)
                              (%findings-to-redact findings decision)
                              findings))
               (details (list :run run :point point :resource resource
                              :findings findings :decision decision))
               (outcome (cond ((not (eq effect :allow))
                               (%offer-flagged
                                (apply #'make-condition 'agent-content-flagged details)))
                              (redacting :redacted)
                              (t :accepted)))
               (rule (policy:decision-rule decision)))
          (%emit run :guardrail
                 (list :point point :resource resource :findings findings
                       :effect effect :outcome outcome
                       :rule (and rule (policy:policy-rule-id rule))
                       :decision decision))
          (values (if (eq outcome :redacted) (redact-content text redacting) text)
                  (and (eq outcome :refused)
                       (apply #'make-condition 'agent-content-refused details)))))))

;;; The check points

(defun %guard-parts (run point parts &optional (resource "*"))
  "PARTS with their text parts checked. → (values PARTS CHANGED-P); a refusal is
signalled as an error."
  (let ((changed nil))
    (values (mapcar (lambda (part)
                      (if (llm-text-part-p part)
                          (multiple-value-bind (text refusal)
                              (%guard-text run point (llm-text-part-text part) resource)
                            (when refusal (error refusal))
                            (if (eq text (llm-text-part-text part))
                                part
                                (progn (setf changed t) (make-llm-text-part :text text))))
                          part))
                    parts)
            changed)))

(defun %guard-input (run)
  "Check the user turns that came into RUN's history since the last call."
  (when (%extra run :guardrails)
    (setf (agent-run-turns run)
          (mapcar (lambda (turn)
                    (if (and (eq :user (llm-turn-role turn))
                             (not (member turn (%agent-run-guarded-turns run) :test #'eq)))
                        (multiple-value-bind (parts changed)
                            (%guard-parts run :input (llm-turn-parts turn))
                          (if changed (make-llm-turn :role :user :parts parts) turn))
                        turn))
                  (agent-run-turns run))
          (%agent-run-guarded-turns run)
          (remove :user (agent-run-turns run) :key #'llm-turn-role :test-not #'eq))))

(defun %guard-response (run response)
  "RESPONSE as RUN's guardrails let it into history."
  (multiple-value-bind (parts changed) (%guard-parts run :output (llm-response-parts response))
    (if changed
        ;; ITEMS and OUTPUT hold the text as it was.
        (make-llm-response :parts parts :id (llm-response-id response)
                           :model (llm-response-model response)
                           :finish-reason (llm-response-finish-reason response)
                           :usage (llm-response-usage response))
        response)))

(defun %guard-tool-arguments (run call)
  "Check the arguments of CALL, a part of the committed assistant turn. → the
denial of a refused call, or NIL."
  (let ((arguments (llm-tool-call-part-arguments call))
        (name (llm-tool-call-part-name call)))
    (multiple-value-bind (text refusal) (%guard-text run :tool-arguments arguments name)
      (setf (llm-tool-call-part-arguments call)
            (if refusal
                (redact-content arguments (agent-content-flagged-findings refusal))
                text))
      (and refusal
           (make-condition 'tool-permission-denied
                           :action name :feedback (princ-to-string refusal))))))

(defun %guard-tool-output (run inv)
  "Check the result of INV before it enters history."
  (let ((name (agent-invocation-name inv)))
    (flet ((withhold (refusal)
             (setf (agent-invocation-result inv)
                   (format nil "The output of ~a was withheld. ~a" name refusal)
                   (agent-invocation-error-p inv) t
                   (agent-invocation-parts inv) nil
                   (agent-invocation-structured inv) nil)))
      (multiple-value-bind (text refusal)
          (%guard-text run :tool-output (agent-invocation-result inv) name)
        (cond
          (refusal (withhold refusal))
          (t
           (unless (eq text (agent-invocation-result inv))
             (setf (agent-invocation-result inv) text
                   (agent-invocation-structured inv) nil))
           (handler-case
               (setf (agent-invocation-parts inv)
                     (values (%guard-parts run :tool-output (agent-invocation-parts inv) name)))
             (agent-content-refused (c) (withhold c)))))))))
