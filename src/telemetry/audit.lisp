(in-package #:ai-agent-protocol/telemetry)

;;; Optional telemetry audit trail (#60).
;;;
;;; Thin consumer instrumentation: no core dependency on telemetry-protocol.
;;; The core calls OBSERVE-AGENT-RUN for every run event and for the initial
;;; permission decision on each invocation; this system turns those, and the
;;; callbacks around runs and tools, into span attributes, span events and a
;;; permission counter. Existing :permission / :invocation events are still
;;; delivered to the caller's ON-EVENT unchanged.

;;; --- attribute and metric names ---------------------------------------------

(defparameter +gen-ai-agent-step+ "gen_ai.agent.step"
  "Current/last step number of an invoke_agent span.")

(defparameter +gen-ai-tool-call-id+ "gen_ai.tool.call.id"
  "Call id of the invocation an execute_tool span (or nested invoke_agent) runs for.")

(defparameter +gen-ai-tool-call-arguments+ "gen_ai.tool.call.arguments"
  "Opt-in, redacted and capped tool arguments attribute.")

(defparameter +gen-ai-tool-call-result+ "gen_ai.tool.call.result"
  "Opt-in, redacted and capped tool result attribute.")

(defparameter +gen-ai-usage-cost+ "gen_ai.usage.cost"
  "Total USD usage cost on an invoke_agent span, when model prices are known.")

(defparameter +permission-event+ "permission"
  "Span event name for permission decisions and approvals/denials.")

(defparameter +permission-metric+ "ai_agent.permission.decisions"
  "Counter of permission decisions by effect and tool name.")

(defparameter +permission-effect+ "ai_agent.permission.effect"
  "permit, ask or forbid.")

(defparameter +permission-rule+ "ai_agent.permission.rule"
  "The deciding rule, or policy/default.")

(defparameter +permission-resources+ "ai_agent.permission.resources"
  "Comma-separated resources the decision applied to.")

(defparameter +permission-by+ "ai_agent.permission.by"
  "Who approved or rejected an ask: user, policy or unattended.")

(defparameter +permission-decision+ "ai_agent.permission.decision"
  "The denial decision keyword when applicable: deny, rejected or unattended.")

(defparameter +permission-always+ "ai_agent.permission.always"
  "T when an approval saved always-allow rules for this call.")

(defparameter +permission-phase+ "ai_agent.permission.phase"
  "decision, approval or denial.")

(defun %content-redaction-patterns ()
  (let* ((policy (or *redaction-policy*
                     (and *tracer-provider*
                          (ignore-errors
                            (tracer-provider-redaction-policy *tracer-provider*))))))
    (if (typep policy 'redaction-policy)
        (or (redaction-policy-patterns policy) *default-redaction-patterns*)
        *default-redaction-patterns*)))

(defun %pattern-variants (pattern)
  (let ((p (string-downcase pattern)))
    (remove-duplicates (list p (remove #\- p) (remove #\_ p)) :test #'string=)))

(defun %match-at (string pattern pos)
  (let ((n (length pattern)))
    (and (<= (+ pos n) (length string))
         (loop for i from 0 below n
               always (char-equal (char string (+ pos i)) (char pattern i))))))

(defun %key-boundary-before-p (string pos)
  (or (zerop pos)
      (let ((c (char string (1- pos))))
        (or (not (or (alphanumericp c) (char= c #\_)))
            (and (or (lower-case-p c) (digit-char-p c))
                 (upper-case-p (char string pos)))))))

(defun %key-boundary-after-p (string pos)
  (or (>= pos (length string))
      (let ((c (char string pos)))
        (not (or (alphanumericp c) (char= c #\_))))))

(defun %secret-match-at (string patterns pos)
  "Length of the secret key pattern matching at POS, or NIL."
  (dolist (pattern patterns)
    (dolist (variant (%pattern-variants pattern))
      (let ((end (+ pos (length variant))))
        (when (and (%match-at string variant pos)
                   (%key-boundary-before-p string pos)
                   (%key-boundary-after-p string end))
          (return-from %secret-match-at (length variant)))))))

(defun %redact-value-at (string key-end)
  "Find KEY-END's value in STRING. → (values END REPLACEMENT VALUE-START) or NIL."
  (let* ((n (length string))
         (i key-end))
    ;; A closing quote, whitespace, and optionally an opening quote before : or =.
    (loop while (and (< i n)
                     (member (char string i)
                             '(#\Space #\Tab #\Newline #\Return #\" #\')))
          do (incf i))
    (when (and (< i n) (member (char string i) '(#\: #\=)))
      (incf i)
      (loop while (and (< i n) (member (char string i) '(#\Space #\Tab #\Newline #\Return)))
            do (incf i))
      (let ((value-start i))
        (when (< value-start n)
          (let ((q (char string value-start)))
            (if (or (char= q #\") (char= q #\'))
                (let ((end (loop with escaped = nil
                                 for j from (1+ value-start) below n
                                 for c = (char string j)
                                 when (and (char= c q) (not escaped))
                                   return j
                                 do (setf escaped (and (not escaped) (char= c #\\))))))
                  (values (if end (1+ end) n)
                          (format nil "~c[REDACTED]~c" q q)
                          value-start))
                (let ((end (loop for j from value-start below n
                                 for c = (char string j)
                                 when (member c '(#\, #\& #\; #\Newline #\Return
                                                  #\} #\] #\)))
                                   return j)))
                  (values (or end n) "[REDACTED]" value-start)))))))))

(defun redact-tool-content (string &optional patterns)
  "Return STRING with the values of secret-looking keys replaced by [REDACTED].
PATTERNS defaults to the active redaction policy's patterns. Handles JSON-ish
\"key\": \"value\", key=value, key: value and Authorization-like headers;
keys such as input_tokens or max_tokens are left alone."
  (let* ((text (if (stringp string) string (princ-to-string string)))
         (patterns (or patterns (%content-redaction-patterns)))
         (n (length text))
         (i 0)
         (out (make-string-output-stream)))
    (loop while (< i n)
          do (let* ((matched (%secret-match-at text patterns i)))
               (if (null matched)
                   (progn (write-char (char text i) out) (incf i))
                   (multiple-value-bind (end replacement value-start)
                       (%redact-value-at text (+ i matched))
                     (if (null end)
                         (progn (write-char (char text i) out) (incf i))
                         (progn
                           (write-string text out :start i :end value-start)
                           (write-string replacement out)
                           (setf i end)))))))
    (get-output-stream-string out)))

(defvar *capture-tool-content* nil
  "When non-NIL, execute_tool spans carry tool arguments and results, redacted
and capped by *TOOL-CONTENT-REDACTOR* / *TOOL-CONTENT-SIZE-LIMIT*. Off by
default.")

(defvar *tool-content-size-limit* 4096
  "Maximum characters stored for one tool arguments or result attribute, or NIL
for no cap. Applied after redaction.")

(defvar *tool-content-redactor* #'redact-tool-content
  "Function of a content string returning the redacted string, T for
REDACT-TOOL-CONTENT, or NIL to store content unredacted.")

(defun %cap-tool-content (text)
  (let ((limit *tool-content-size-limit*))
    (if (and (integerp limit) (>= limit 0) (> (length text) limit))
        (let ((marker " [truncated]"))
          (if (<= limit (length marker))
              (subseq text 0 limit)
              (concatenate 'string
                           (subseq text 0 (- limit (length marker)))
                           marker)))
        text)))

(defun %tool-content-value (content)
  (when (and *capture-tool-content* content)
    (let* ((text (if (stringp content) content (princ-to-string content)))
           (redactor *tool-content-redactor*)
           (redacted (cond ((null redactor) text)
                           ((functionp redactor) (funcall redactor text))
                           ((eq redactor t) (redact-tool-content text))
                           (t text))))
      (%cap-tool-content (if (stringp redacted)
                             redacted
                             (princ-to-string redacted))))))

(defun %keyword-string (x)
  (cond ((null x) nil)
        ((stringp x) x)
        ((symbolp x) (string-downcase (symbol-name x)))
        (t (princ-to-string x))))

(defun %condition-name (c)
  (and c (string-downcase (symbol-name (type-of c)))))

(defun %condition-error-type (c)
  (cond ((null c) "error")
        ((typep c 'tool-permission-denied) "permission_denied")
        ((typep c 'tool-input-error) "invalid_tool_arguments")
        ((typep c 'tool-timeout) "timeout")
        ((typep c 'tool-unavailable) "tool_unavailable")
        ((typep c 'agent-timeout) "timeout")
        (t (%condition-name c))))

(defun %rule-string (rule)
  (cond ((null rule) nil)
        ((typep rule 'permission-rule)
         (format nil "~a ~a ~a"
                 (permission-rule-action rule)
                 (permission-rule-resource rule)
                 (%keyword-string (permission-rule-effect rule))))
        ((stringp rule) rule)
        (t (princ-to-string rule))))

(defun %resources-string (resources)
  (when resources
    (format nil "~{~a~^, ~}"
            (mapcar (lambda (r) (if (stringp r) r (princ-to-string r)))
                    resources))))

(defun %plist-remove-nils (plist)
  (loop for (k v) on plist by #'cddr
        when v append (list k v)))

(defun %permission-effect-string (effect)
  (case effect
    ((:allow :permit) "permit")
    (:ask "ask")
    ((:deny :forbid) "forbid")
    (t (%keyword-string effect))))

(defun %model-id-string (model)
  (cond ((null model) nil)
        ((llm-model-info-p model) (llm-model-info-id model))
        ((stringp model) model)
        ((symbolp model) (string-downcase (symbol-name model)))
        (t (princ-to-string model))))

(defun %model-info (backend model)
  (let ((id (%model-id-string model)))
    (when (and backend id)
      (or (and *llm-catalog*
               (let ((provider
                       (find-if (lambda (p) (eq backend (llm-provider-backend p)))
                                (ignore-errors (list-providers *llm-catalog*)))))
                 (and provider
                      (find-if (lambda (m)
                                 (and (llm-model-info-p m)
                                      (equal (llm-model-info-id m) id)))
                               (llm-provider-models provider)))))
          (ignore-errors (backend-model-info backend id))))))

(defun %agent-request-model (agent)
  (let ((b (ai-agent-backend agent)))
    (or (ai-agent-model agent)
        (and b (ignore-errors (backend-model b))))))

(defun %tool-result-text (result)
  (typecase result
    (string result)
    (agent-tool-output (or (agent-tool-output-text result) ""))
    (t (princ-to-string result))))

;;; --- per-run state ----------------------------------------------------------

(defclass run-telemetry-state ()
  ((run :initarg :run :accessor %state-run :initform nil)
   (backend :initarg :backend :reader %state-backend)
   (span :initarg :span :reader %state-span)
   (ended-p :accessor %state-ended-p :initform nil)
   (step :initarg :step :accessor %state-step :initform nil)
   (agent-name :initarg :agent-name :accessor %state-agent-name :initform nil)
   (request-model :initarg :request-model :accessor %state-request-model :initform nil)
   (tool-call-id :initarg :tool-call-id :accessor %state-tool-call-id :initform nil)
   (tool-spans :reader %state-tool-spans
               :initform (make-hash-table :test #'equal))
   (invocations :reader %state-invocations
                :initform (make-hash-table :test #'equal))
   (usage-input :accessor %state-usage-input :initform 0)
   (usage-output :accessor %state-usage-output :initform 0)
   (usage-cache-read :accessor %state-usage-cache-read :initform 0)
   (usage-cache-write :accessor %state-usage-cache-write :initform 0)
   (usage-seen-p :accessor %state-usage-seen-p :initform nil)
   (cost :accessor %state-cost :initform 0d0)
   (cost-seen-p :accessor %state-cost-seen-p :initform nil)))

(defstruct (invocation-telemetry (:conc-name %inv-))
  (effect nil)
  (rule nil)
  (resources nil)
  (always-rules nil)
  (resolution-recorded-p nil)
  (forbid-recorded-p nil))

(defvar *run-states* (make-hash-table :test 'eq))
(defvar *run-states-lock* (bt:make-lock "ai-agent-telemetry-runs"))

(defvar *current-run-state* nil
  "Current run's RUN-TELEMETRY-STATE, propagated with the telemetry context.")

(defvar *current-tool-call-id* nil
  "Innermost tool call id while an invocation/user handler runs, propagated.")

(dolist (s '(*telemetry-backend* *tracer-provider* *redaction-policy*
             *current-span* *current-trace-id* *telemetry-attributes*
             *current-run-state* *current-tool-call-id*
             *capture-tool-content* *tool-content-size-limit*
             *tool-content-redactor*))
  (pushnew s *propagated-specials*))

(defun %register-run-state (state run)
  (setf (%state-run state) run)
  (bt:with-lock-held (*run-states-lock*)
    (setf (gethash run *run-states*) state))
  state)

(defun %unregister-run-state (state)
  (let ((run (%state-run state)))
    (when run
      (bt:with-lock-held (*run-states-lock*)
        (when (eq (gethash run *run-states*) state)
          (remhash run *run-states*))))))

(defun %lookup-run-state (run)
  (and run
       (bt:with-lock-held (*run-states-lock*)
         (gethash run *run-states*))))

(defmacro %with-run-state ((state) &body body)
  (let ((s (gensym "STATE")))
    `(let* ((,s ,state)
            (*current-run-state* ,s)
            (*telemetry-backend* (%state-backend ,s))
            (*current-span* (%state-span ,s))
            (*current-trace-id* (telemetry-span-trace-id (%state-span ,s))))
       ,@body)))

(defun %start-run-state (agent &key run conversation-id request-model tool-call-id)
  (let* ((be *telemetry-backend*)
         (request-model (or request-model (%agent-request-model agent)))
         (span (start-span be "invoke_agent"))
         (state (make-instance 'run-telemetry-state
                               :run run :backend be :span span
                               :agent-name (ai-agent-name agent)
                               :request-model request-model
                               :tool-call-id tool-call-id)))
    (instrument-gen-ai-span
     span
     :operation-name "invoke_agent"
     :agent-name (ai-agent-name agent)
     :request-model request-model
     :backend be)
    (when tool-call-id
      (set-span-attribute be span +gen-ai-tool-call-id+ tool-call-id))
    (when conversation-id
      (set-span-attribute be span telemetry-protocol:+gen-ai-conversation-id+
                          (if (stringp conversation-id)
                              conversation-id
                              (princ-to-string conversation-id))))
    (when run (%register-run-state state run))
    state))

(defun %invocation-key (inv)
  (cond ((null inv) "")
        ((agent-invocation-id inv) (princ-to-string (agent-invocation-id inv)))
        (t (princ-to-string inv))))

(defun %invocation-info (state inv)
  (let* ((table (%state-invocations state))
         (key (%invocation-key inv))
         (info (gethash key table)))
    (or info (setf (gethash key table) (make-invocation-telemetry)))))

(defun %ensure-tool-span (state run inv)
  (declare (ignore run))
  (let* ((key (%invocation-key inv))
         (table (%state-tool-spans state))
         (span (gethash key table)))
    (unless span
      (let ((name (agent-invocation-name inv)))
        (setf span
              (start-span (%state-backend state) "execute_tool"
                          :parent (%state-span state)
                          :attributes
                          (%plist-remove-nils
                           (list telemetry-protocol:+gen-ai-operation-name+
                                 "execute_tool"
                                 telemetry-protocol:+gen-ai-tool-name+
                                 (if (stringp name) name (princ-to-string name))
                                 +gen-ai-tool-call-id+ key
                                 +gen-ai-tool-call-arguments+
                                 (%tool-content-value
                                  (agent-invocation-arguments inv)))))
              (gethash key table) span)))
    span))

(defun %end-tool-span (state inv status &key error-type result-text)
  (when state
    (let ((span (gethash (%invocation-key inv) (%state-tool-spans state))))
      (when span
        (let* ((be (%state-backend state))
               (result (or (and inv (agent-invocation-result inv)) result-text))
               (attributes
                 (%plist-remove-nils
                  (list telemetry-protocol:+error-type+ error-type
                        +gen-ai-tool-call-result+
                        (and *capture-tool-content* result
                             (%tool-content-value result))))))
          (when (and error-type (telemetry-span-ended-p span))
            (set-span-attribute be span telemetry-protocol:+error-type+ error-type))
          (unless (telemetry-span-ended-p span)
            (end-span be span :status status :attributes attributes))))
      span)))

(defun %record-permission-event (state inv effect rule resources
                                 &key by decision always phase)
  (let* ((be (%state-backend state))
         (tool-name (and inv (agent-invocation-name inv)))
         (tool-name (and tool-name
                         (if (stringp tool-name)
                             tool-name
                             (princ-to-string tool-name))))
         (rule-text (or (%rule-string rule)
                        (and (eq decision :deny) "policy")
                        "default"))
         (attributes
           (%plist-remove-nils
            (list telemetry-protocol:+gen-ai-tool-name+ tool-name
                  +gen-ai-tool-call-id+ (and inv (agent-invocation-id inv))
                  +permission-effect+ effect
                  +permission-rule+ rule-text
                  +permission-resources+ (%resources-string resources)
                  +permission-by+ (%keyword-string by)
                  +permission-decision+ (%keyword-string decision)
                  +permission-always+ (and always t)
                  +permission-phase+ phase))))
    (add-span-event be (%state-span state) +permission-event+
                    :attributes attributes)
    (record-metric be +permission-metric+ 1
                   :unit "1"
                   :attributes (list telemetry-protocol:+gen-ai-tool-name+
                                     (or tool-name "unknown")
                                     +permission-effect+ effect))
    attributes))

(defun %handle-permission-decision (state payload)
  (let* ((inv (getf payload :invocation))
         (effect (getf payload :effect))
         (rule (getf payload :rule))
         (resources (getf payload :resources))
         (phase (getf payload :phase)))
    (when (eq phase :initial)
      (let ((info (%invocation-info state inv)))
        (setf (%inv-effect info) effect
              (%inv-rule info) rule
              (%inv-resources info) resources)
        ;; A deny is recorded once, from the :permission denial event that
        ;; follows (it carries the condition, decision and who decided).
        (unless (eq effect :deny)
          (%record-permission-event state inv (%permission-effect-string effect)
                                    rule resources :phase "decision"))))))

(defun %handle-permission-event (state payload)
  (let ((inv (getf payload :invocation))
        (condition (getf payload :condition))
        (rules (getf payload :rules)))
    (cond
      (condition
       (let* ((info (%invocation-info state inv))
              (decision (or (getf payload :decision)
                            (and (typep condition 'tool-permission-denied)
                                 (tool-permission-denied-decision condition))))
              (by (getf payload :by))
              (rule (and (typep condition 'tool-permission-denied)
                         (tool-permission-denied-rule condition)))
              (resources (and (typep condition 'tool-permission-denied)
                              (or (tool-permission-denied-call-resources condition)
                                  (tool-permission-denied-resources condition)))))
         (setf (%inv-forbid-recorded-p info) t)
         (%record-permission-event state inv "forbid" rule resources
                                   :by by :decision decision :phase "denial")))
      (rules
       (let ((info (%invocation-info state inv)))
         (setf (%inv-always-rules info) rules))))))

(defun %record-run-event (state name attributes)
  (add-span-event (%state-backend state) (%state-span state) name
                  :attributes (%plist-remove-nils attributes)))

(defun %handle-invocation-event (state run inv)
  (let ((status (agent-invocation-status inv))
        (info (%invocation-info state inv)))
    (when (member status '(:approved :running :done :error :denied) :test #'eq)
      (%ensure-tool-span state run inv)
      (case status
        (:approved
         (when (and (eq (%inv-effect info) :ask)
                    (not (%inv-resolution-recorded-p info)))
           (setf (%inv-resolution-recorded-p info) t)
           (%record-permission-event
            state inv "permit"
            (or (%inv-rule info) "default")
            (%inv-resources info)
            :by :user
            :always (%inv-always-rules info)
            :phase "approval")))
        (:running nil)
        (:done
         (if (agent-invocation-error-p inv)
             (%end-tool-span state inv :error :error-type "tool_error")
             (%end-tool-span state inv :ok)))
        (:error
         (%end-tool-span state inv :error :error-type "tool_error"))
        (:denied
         (unless (%inv-forbid-recorded-p info)
           (setf (%inv-forbid-recorded-p info) t)
           (%record-permission-event state inv "forbid" "policy"
                                     (%inv-resources info)
                                     :phase "denial"))
         (%end-tool-span state inv :error :error-type "permission_denied"))))))

(defun %record-response (state run response)
  (let* ((be (%state-backend state))
         (span (%state-span state))
         (usage (llm-response-usage response))
         (model (llm-response-model response))
         (agent (and run (agent-run-agent run))))
    (when model
      (set-span-attribute be span telemetry-protocol:+gen-ai-response-model+ model))
    (when usage
      (setf (%state-usage-seen-p state) t)
      (incf (%state-usage-input state) (or (llm-usage-input-tokens usage) 0))
      (incf (%state-usage-output state) (or (llm-usage-output-tokens usage) 0))
      (incf (%state-usage-cache-read state) (or (llm-usage-cache-read-tokens usage) 0))
      (incf (%state-usage-cache-write state) (or (llm-usage-cache-write-tokens usage) 0))
      (let* ((backend (and agent (ai-agent-backend agent)))
             (model-or-request
               (or model
                   (%state-request-model state)
                   (and agent (ai-agent-model agent))
                   (and backend (ignore-errors (backend-model backend)))))
             (info (and backend (%model-info backend model-or-request))))
        (when info
          (let ((cost (llm-usage-cost usage info)))
            (when (numberp cost)
              (incf (%state-cost state) cost)
              (setf (%state-cost-seen-p state) t))))))))

(defun %run-finish-attributes (state run)
  (let ((reason (and run (agent-run-finish-reason run))))
    (%plist-remove-nils
     (list +gen-ai-agent-step+ (or (%state-step state)
                                   (and run (agent-run-step run)))
           telemetry-protocol:+gen-ai-response-finish-reasons+
           (and reason (%keyword-string reason))
           telemetry-protocol:+gen-ai-usage-input-tokens+
           (and (%state-usage-seen-p state) (%state-usage-input state))
           telemetry-protocol:+gen-ai-usage-output-tokens+
           (and (%state-usage-seen-p state) (%state-usage-output state))
           telemetry-protocol:+gen-ai-usage-cache-read-input-tokens+
           (and (%state-usage-seen-p state)
                (plusp (%state-usage-cache-read state))
                (%state-usage-cache-read state))
           telemetry-protocol:+gen-ai-usage-cache-creation-input-tokens+
           (and (%state-usage-seen-p state)
                (plusp (%state-usage-cache-write state))
                (%state-usage-cache-write state))
           +gen-ai-usage-cost+
           (and (%state-cost-seen-p state) (%state-cost state))))))

(defun %finish-run-state (state run status &key error-type condition)
  (unless (%state-ended-p state)
    (let* ((be (%state-backend state))
           (span (%state-span state))
           (attributes (%run-finish-attributes state run)))
      (when condition (record-span-exception be span condition))
      (when error-type
        (setf attributes
              (append (list telemetry-protocol:+error-type+ error-type)
                      attributes)))
      (setf (%state-ended-p state) t)
      (maphash (lambda (key tool-span)
                 (declare (ignore key))
                 (when (and tool-span (not (telemetry-span-ended-p tool-span)))
                   (end-span be tool-span :status :error)))
               (%state-tool-spans state))
      (end-span be span :status status :attributes attributes)
      (%unregister-run-state state))))

(defun %handle-finished (state run payload)
  (let* ((r (or payload run))
         (reason (and r (agent-run-finish-reason r))))
    (when r (setf (%state-step state) (agent-run-step r)))
    (unless (member reason '(:approval :deferred) :test #'eq)
      (%finish-run-state state r :ok))))

(defun %handle-handoff (state specialist)
  (let* ((from (%state-agent-name state))
         (to (and specialist (ai-agent-name specialist))))
    (setf (%state-agent-name state) to)
    (when to
      (set-span-attribute (%state-backend state) (%state-span state)
                          telemetry-protocol:+gen-ai-agent-name+ to))
    (%record-run-event state "handoff"
                       (list "ai_agent.handoff.from" from
                             "ai_agent.handoff.to" to))))

(defun %handle-subagent (state payload)
  (let* ((task (getf payload :task))
         (condition (getf payload :condition)))
    (%record-run-event
     state "subagent"
     (list "ai_agent.subagent.event" (%keyword-string (getf payload :event))
           "ai_agent.subagent.id" (and task (subagent-task-id task))
           "ai_agent.subagent.name" (and task (subagent-task-name task))
           "ai_agent.subagent.status"
           (and task (%keyword-string (subagent-task-status task)))
           "ai_agent.subagent.condition" (%condition-name condition)))))

(defun %handle-waiting (state tasks)
  (%record-run-event
   state "waiting"
   (list "ai_agent.waiting.count" (length tasks)
         "ai_agent.waiting.ids"
         (and tasks (format nil "~{~a~^, ~}"
                            (mapcar #'subagent-task-id tasks)))
         "ai_agent.waiting.names"
         (and tasks (format nil "~{~a~^, ~}"
                            (mapcar #'subagent-task-name tasks))))))

;;; --- public hook method -----------------------------------------------------

(defun %live-run-state (run)
  "RUN's state while its span is open, or NIL. The first event of a run gives it
the state its caller started."
  (let ((state (%lookup-run-state run))
        (current *current-run-state*))
    (when (and (null state)
               current
               (or (null (%state-run current)) (eq (%state-run current) run)))
      (unless (eq (%state-run current) run)
        (%register-run-state current run))
      (setf state current))
    (and state (not (%state-ended-p state)) state)))

(defmacro %define-run-observer (kind (state run payload) &body body)
  "The OBSERVE-AGENT-RUN method for KIND: BODY with STATE bound to the state of
RUN's open span. Skipped when there is none."
  `(defmethod observe-agent-run ((,run agent-run) (kind (eql ,kind)) ,payload)
     (declare (ignorable ,payload))
     (let ((,state (%live-run-state ,run)))
       (when ,state
         ,@body))
     nil))

(%define-run-observer :started (state run payload)
                      (let ((conversation (agent-run-session run)))
                        (when conversation
                          (set-span-attribute (%state-backend state) (%state-span state)
                                              telemetry-protocol:+gen-ai-conversation-id+
                                              (princ-to-string conversation)))))

(%define-run-observer :step (state run step)
                      (setf (%state-step state) step)
                      (set-span-attribute (%state-backend state) (%state-span state)
                                          +gen-ai-agent-step+ step))

(%define-run-observer :response (state run response)
                      (%record-response state run response))

(%define-run-observer :invocation (state run invocation)
                      (%handle-invocation-event state run invocation))

(%define-run-observer :permission (state run payload)
                      (%handle-permission-event state payload))

(%define-run-observer :permission-decision (state run payload)
                      (%handle-permission-decision state payload))

(%define-run-observer :guardrail (state run payload)
  (%record-run-event
   state "guardrail"
   (list "ai_agent.guardrail.point" (%keyword-string (getf payload :point))
         "ai_agent.guardrail.resource" (getf payload :resource)
         "ai_agent.guardrail.effect"
         (%permission-effect-string (getf payload :effect))
         "ai_agent.guardrail.outcome" (%keyword-string (getf payload :outcome))
         "ai_agent.guardrail.rule" (getf payload :rule)
         "ai_agent.guardrail.findings"
         (format nil "~{~a~^, ~}"
                 (remove-duplicates
                  (mapcar #'content-finding-kind (getf payload :findings))
                  :test #'equal)))))

(%define-run-observer :retry (state run payload)
                      (%record-run-event
                       state "retry"
                       (list "ai_agent.retry.reason" (%keyword-string (getf payload :reason))
                             "ai_agent.retry.attempt" (getf payload :attempt)
                             "ai_agent.retry.delay" (getf payload :delay)
                             "ai_agent.retry.max_attempts" (getf payload :max-attempts)
                             "ai_agent.retry.status" (getf payload :status)
                             "ai_agent.retry.retry_after" (getf payload :retry-after)
                             "ai_agent.retry.condition" (%condition-name (getf payload :condition)))))

(%define-run-observer :compacted (state run payload)
                      (%record-run-event
                       state "compacted"
                       (list "ai_agent.compacted.reason" (%keyword-string (getf payload :reason))
                             "ai_agent.compacted.before" (getf payload :before)
                             "ai_agent.compacted.after" (getf payload :after)
                             "ai_agent.compacted.keep" (getf payload :keep)
                             "ai_agent.compacted.tokens_before" (getf payload :tokens-before))))

(%define-run-observer :wrap-up (state run step)
                      (%record-run-event state "wrap-up" (list "ai_agent.step" step)))

(%define-run-observer :handoff (state run specialist)
                      (%handle-handoff state specialist))

(%define-run-observer :subagent (state run payload)
                      (%handle-subagent state payload))

(%define-run-observer :waiting (state run tasks)
                      (%handle-waiting state tasks))

(%define-run-observer :inbox (state run turns)
                      (%record-run-event state "inbox" (list "ai_agent.turns.count" (length turns))))

(%define-run-observer :undelivered (state run turns)
                      (%record-run-event state "undelivered" (list "ai_agent.turns.count" (length turns))))

(%define-run-observer :finished (state run payload)
                      (%handle-finished state run payload))

;;; --- callback/error handling around runs ------------------------------------

(defun %without-keyword-args (args keys)
  (loop for (k v) on args by #'cddr
        unless (member k keys :test #'eq)
          collect k and collect v))

(defun %with-callback-args (args callback error-callback)
  (append (list :callback callback :error-callback error-callback)
          (%without-keyword-args args '(:callback :error-callback))))

(defun %handle-run-error (state condition)
  (unless (%state-ended-p state)
    (let ((run (%state-run state)))
      (%finish-run-state state run :error
                         :error-type (%condition-error-type condition)
                         :condition condition))))

(defun %handle-run-callback (state run)
  (let ((reason (and run (agent-run-finish-reason run))))
    (unless (member reason '(:approval :deferred) :test #'eq)
      (%finish-run-state state run :ok))))

(defun %call-with-run-state (state next args callback error-callback)
  "Call NEXT with the keyword ARGS under STATE, which ends with the run: in
CALLBACK, in ERROR-CALLBACK or on an error signalled here."
  (handler-case
      (%with-run-state (state)
        (apply next
               (%with-callback-args
                args
                (lambda (run)
                  (%handle-run-callback state run)
                  (when callback (funcall callback run)))
                (lambda (condition)
                  (%handle-run-error state condition)
                  (funcall (or error-callback #'error) condition)))))
    (error (condition)
      (%handle-run-error state condition)
      (error condition))))

(defmethod run-ai-agent-async :around ((agent ai-agent) turns
                                       &rest args &key callback error-callback
                                       &allow-other-keys)
  (%call-with-run-state (%start-run-state agent
                                          :request-model (%agent-request-model agent)
                                          :tool-call-id *current-tool-call-id*)
                        (lambda (&rest args)
                          (apply #'call-next-method agent turns args))
                        args callback error-callback))

(defmethod resume-ai-agent-async :around ((run agent-run) &rest args
                                          &key callback error-callback
                                          &allow-other-keys)
  (let ((state (%lookup-run-state run)))
    (if (null state)
        (apply #'call-next-method run args)
        (%call-with-run-state state
                              (lambda (&rest args)
                                (apply #'call-next-method run args))
                              args callback error-callback))))

(defmethod continue-ai-agent-async :around ((run agent-run) message &rest args
                                            &key callback error-callback)
  "A continued run is a new invoke_agent span of the same conversation (#105)."
  (if (member (agent-run-finish-reason run) '(:approval :deferred) :test #'eq)
      ;; Refused: the paused run keeps its open span.
      (call-next-method)
      (%call-with-run-state (or (%lookup-run-state run) ; still going
                                (%start-run-state (agent-run-agent run)
                                                  :run run
                                                  :conversation-id (agent-run-session run)
                                                  :tool-call-id *current-tool-call-id*))
                            (lambda (&rest args)
                              (apply #'call-next-method run message args))
                            args callback error-callback)))

(defmethod invoke-tool-async :around (source name arguments
                                      &key context callback error-callback)
  (let* ((run (and (consp context) (getf context :run)))
         (inv (and (consp context) (getf context :invocation)))
         (state (or (and run (%lookup-run-state run))
                    (let ((current *current-run-state*))
                      (and current
                           (or (null run) (eq run (%state-run current)))
                           current))))
         (be (if state (%state-backend state) *telemetry-backend*))
         (span (if (and state inv)
                   (%ensure-tool-span state run inv)
                   (let ((span (start-span
                                be "execute_tool"
                                :attributes
                                (%plist-remove-nils
                                 (list +gen-ai-tool-call-id+
                                       (and inv (agent-invocation-id inv))
                                       +gen-ai-tool-call-arguments+
                                       (and inv *capture-tool-content*
                                            (%tool-content-value
                                             (agent-invocation-arguments inv))))))))
                     (instrument-gen-ai-span
                      span
                      :operation-name "execute_tool"
                      :tool-name (if (stringp name) name (princ-to-string name))
                      :backend be)
                     span))))
    (labels ((finish-ok (result)
               (unwind-protect
                    (when callback (funcall callback result))
                 (cond
                   ((and state inv)
                    (unless (telemetry-span-ended-p span)
                      (%end-tool-span state inv :ok
                                      :result-text (%tool-result-text result))))
                   ((and span (not (telemetry-span-ended-p span)))
                    (let ((attributes
                            (%plist-remove-nils
                             (list +gen-ai-tool-call-result+
                                   (and *capture-tool-content*
                                        (%tool-content-value
                                         (%tool-result-text result)))))))
                      (end-span be span :status :ok
                                        :attributes attributes))))))
             (finish-error (condition)
               (unwind-protect
                    (funcall (or error-callback #'error) condition)
                 (cond
                   ((and state inv (eq :done (agent-invocation-status inv)))
                    (unless (telemetry-span-ended-p span)
                      (%end-tool-span state inv :ok)))
                   ((and state inv)
                    (record-span-exception be span condition)
                    (set-span-attribute be span telemetry-protocol:+error-type+
                                        (%condition-error-type condition))
                    (unless (telemetry-span-ended-p span)
                      (%end-tool-span state inv :error
                                      :error-type (%condition-error-type condition))))
                   (t
                    (record-span-exception be span condition)
                    (set-span-attribute be span telemetry-protocol:+error-type+
                                        (%condition-error-type condition))
                    (unless (telemetry-span-ended-p span)
                      (end-span be span :status :error)))))))
      (let ((*current-run-state* (or state *current-run-state*))
            (*current-tool-call-id*
              (or (and inv (agent-invocation-id inv)) *current-tool-call-id*))
            (*current-span* span)
            (*current-trace-id* (telemetry-span-trace-id span))
            (*telemetry-backend* be))
        (call-next-method source name arguments
                          :context context
                          :callback #'finish-ok
                          :error-callback #'finish-error)))))
