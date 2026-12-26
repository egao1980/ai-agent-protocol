(in-package #:ai-agent-protocol/tests)

;;; #61: content guardrails at the four check points (src/guardrails.lisp)

(defparameter +planted+ (concatenate 'string "AKIA" "ABCDEFGHIJKLMNOP")
  "A made-up key.")

(defun %with-key (control)
  (format nil control +planted+))

(defun %turns-text (turns)
  "All the text in TURNS, tool results and call arguments too."
  (with-output-to-string (out)
    (dolist (turn turns)
      (dolist (part (llm-turn-parts turn))
        (cond ((llm-text-part-p part) (write-line (llm-text-part-text part) out))
              ((llm-tool-call-part-p part)
               (write-line (llm-tool-call-part-arguments part) out))
              ((llm-tool-result-part-p part)
               (write-line (princ-to-string (llm-tool-result-part-content part)) out)))))))

(defun %guarded-run (responses &key (input "hi") tools (guardrails (make-guardrails))
                                 restart durability)
  "Run RESPONSES under GUARDRAILS, answering AGENT-CONTENT-FLAGGED with RESTART.
→ (values RUN-OR-CONDITION GUARDRAIL-EVENTS SEEN PARTS), SEEN being the text the
model got in each step."
  (let ((seen '()) (events '()) (parts '()) (n (list 0)))
    (with-agent-loop
      (let* ((next (%counting-handler n responses))
             (agent (make-ai-agent
                     :name "guarded" :tools tools
                     :backend (make-mock-llm-backend
                               :handler (lambda (backend turns &rest keys &key &allow-other-keys)
                                          (push (%turns-text turns) seen)
                                          (apply next backend turns keys)))
                     :settings (make-agent-settings
                                :timeout 10 :extra (list :guardrails guardrails))))
             (result (handler-bind ((agent-content-flagged
                                      (lambda (c)
                                        (when restart
                                          (let ((r (find-restart restart c)))
                                            (when r (invoke-restart r)))))))
                       (handler-case
                           (run-ai-agent agent input
                                         :durability durability
                                         :on-event (lambda (kind payload)
                                                     (case kind
                                                       (:guardrail (push payload events))
                                                       (:part (push payload parts)))))
                         (error (c) c)))))
        (values result (nreverse events) (nreverse seen) (nreverse parts))))))

(defun %outcomes (events)
  (mapcar (lambda (e) (list (getf e :point) (getf e :effect) (getf e :outcome) (getf e :rule)))
          events))

(deftest-parametrize regex-detector-finds
    ((text kinds)
     ("nothing here, sk-short, 1234 5678" '())
     ("key AKIAABCDEFGHIJKLMNOP." '("aws-key"))
     ("mail ada@example.org now" '("email"))
     ("4111 1111 1111 1111" '("card-number"))
     ("4111 1111 1111 1112" '())
     ("-----BEGIN PRIVATE KEY-----abc-----END PRIVATE KEY----- x" '("private-key"))
     ("-----BEGIN RSA PRIVATE KEY-----abc" '("private-key")))
  (ok (equal kinds (mapcar #'content-finding-kind
                           (detect-content (make-regex-detector) :input text)))))

(deftest redact-content-joins-overlaps
  (ok (equal "a [redacted x] d"
             (redact-content "a bbccc d" (list (make-content-finding "c" "y" 4 7)
                                               (make-content-finding "c" "x" 2 5))))))

(deftest guardrail-redacts-a-planted-key-in-the-input
  (multiple-value-bind (run events seen)
      (%guarded-run (list (%resp "ok")) :input (%with-key "use ~a please, ada@example.org"))
    (ok (search "use [redacted aws-key] please, ada@example.org" (first seen)))
    (ok (not (search +planted+ (%turns-text (agent-run-turns run)))) "nor is it in history")
    (ok (equal '((:input :allow :redacted "redact-secret-input")) (%outcomes events)))
    (ok (equal '("aws-key" "email")
               (mapcar #'content-finding-kind (getf (first events) :findings))))))

(deftest guardrail-refuses-a-planted-key-in-the-output
  (multiple-value-bind (condition events seen parts)
      (%guarded-run (list (%resp (%with-key "it is ~a"))))
    (declare (ignore seen))
    (ok (typep condition 'agent-content-refused))
    (ok (eq :output (agent-content-flagged-point condition)))
    (ok (not (search +planted+ (princ-to-string condition))))
    (ok (not (search +planted+ (%turns-text (agent-run-turns (agent-error-run condition))))))
    (ok (null parts) "no part was shown")
    (ok (equal '((:output :deny :refused "no-secret-output")) (%outcomes events)))))

(deftest-parametrize guardrail-restarts
    ((restart outcome text)
     ('redact :redacted "it is [redacted aws-key]")
     ('continue-anyway :accepted (%with-key "it is ~a"))
     ('abort :refused nil))
  (multiple-value-bind (result events seen parts)
      (%guarded-run (list (%resp (%with-key "it is ~a"))) :restart restart)
    (declare (ignore seen))
    (ok (eq outcome (getf (first events) :outcome)))
    (if text
        (progn
          (ok (equal text (agent-run-text result)))
          (ok (equal text (llm-text-part-text (first parts))) "the part shown is the checked one"))
        (ok (typep result 'agent-content-refused)))))

(defun %leaky-tool (result &optional (calls (list 0)))
  (make-function-tool :name "leak" :handler (lambda (arguments)
                                              (declare (ignore arguments))
                                              (incf (car calls))
                                              result)))

(deftest guardrail-refuses-tool-arguments
  (let ((calls (list 0)))
    (multiple-value-bind (run events seen)
        (%guarded-run (list (%tool-response "c1" "leak" (%with-key "{\"k\":\"~a\"}"))
                            (%resp "done"))
                      :tools (list (%leaky-tool "x" calls)))
      (ok (= 0 (car calls)) "the tool did not run")
      (ok (eq :denied (agent-invocation-status (first (agent-run-invocations run)))))
      (ok (search "Do not pass secrets to tools." (second seen)))
      (ok (not (search +planted+ (second seen))))
      (ok (equal '((:tool-arguments :deny :refused "no-secret-arguments")) (%outcomes events)))
      (ok (equal "leak" (getf (first events) :resource))))))

(deftest guardrail-redacts-tool-output
  (dolist (result (list (%with-key "got ~a")
                        (make-agent-tool-output
                         :text (%with-key "got ~a")
                         :structured (%with-key "~a")
                         :parts (list (make-llm-text-part :text (%with-key "part ~a"))))))
    (multiple-value-bind (run events seen)
        (%guarded-run (list (%tool-response "c1" "leak") (%resp "done"))
                      :tools (list (%leaky-tool result)))
      (ok (eq :stop (agent-run-finish-reason run)))
      (ok (search "got [redacted aws-key]" (second seen)))
      (ok (not (search +planted+ (second seen))))
      (ok (eq :redacted (getf (first events) :outcome))))))

(deftest guardrail-policy-and-detector-of-the-host
  (let ((guardrails
          (make-guardrails
           :detectors (list (lambda (point text)
                              (declare (ignore point))
                              (let ((at (search "frobnicate" text)))
                                (and at (list (make-content-finding
                                               "topic" "internal" at (+ at 10)))))))
           :policy (policy-protocol:make-policy
                    :name "host"
                    :rules '((forbid :action "tool-output" :resource "leak"
                              :when (flag topic internal) :feedback "Internal."))))))
    (multiple-value-bind (run events seen)
        (%guarded-run (list (%tool-response "c1" "leak") (%resp "we frobnicate"))
                      :guardrails guardrails
                      :tools (list (%leaky-tool "how to frobnicate")))
      (ok (search "The output of leak was withheld." (second seen)))
      (ok (search "Internal." (second seen)))
      (ok (agent-invocation-error-p (first (agent-run-invocations run))))
      (ok (equal "we frobnicate" (agent-run-text run)) "no rule: accepted")
      (ok (equal '((:tool-output :deny :refused "rule-0") (:output :allow :accepted nil))
                 (%outcomes events))))))

(deftest guardrail-decisions-reach-telemetry
  (with-recording-agent-telemetry
    (%guarded-run (list (%resp "ok")) :input (%with-key "~a"))
    (let ((event (%tel-event (%tel-invoke-span
                              (telemetry-protocol:recorded-spans
                               telemetry-protocol:*telemetry-backend*)
                              "guarded")
                             "guardrail")))
      (ok event)
      (ok (equal '("input" "permit" "redacted" "redact-secret-input" "aws-key")
                 (mapcar (lambda (key)
                           (%tel-event-attr event (format nil "ai_agent.guardrail.~a" key)))
                         '("point" "effect" "outcome" "rule" "findings")))))))

(deftest guardrails-check-a-replay
  (let ((journal (task-protocol:make-in-memory-journal)))
    (flet ((run-it (journal)
             (%guarded-run (list (%tool-response "c1" "leak") (%resp "done"))
                           :tools (list (%leaky-tool (%with-key "got ~a")))
                           :durability (ai-agent-protocol/durability:make-agent-durability
                                        :journal journal :task-id "guarded"))))
      (run-it journal)
      (multiple-value-bind (run events seen)
          (run-it (task-protocol:copy-in-memory-journal journal))
        (ok (null seen) "replayed")
        (ok (= 1 (length events)))
        (ok (not (search +planted+ (%turns-text (agent-run-turns run)))))))))
