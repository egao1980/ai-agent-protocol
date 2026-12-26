(in-package #:ai-agent-protocol/tests)

;;; 0.3.0 (#60): run telemetry audit trail: permission decisions and
;;; counter, denied tool spans, run span attributes/usage/cost, retry /
;;; compaction / wrap-up / handoff / subagent / waiting events, opt-in
;;; redacted and capped tool content.

(defun %tel-event (span name)
  (find name (telemetry-protocol:telemetry-span-events span)
        :key #'telemetry-protocol:telemetry-event-name :test #'equal))

(defun %tel-events-named (span name)
  (remove-if-not (lambda (e)
                   (equal name (telemetry-protocol:telemetry-event-name e)))
                 (telemetry-protocol:telemetry-span-events span)))

(defun %tel-span-attr (span key)
  (%tel-attr (telemetry-protocol:telemetry-span-attributes span) key))

(defun %tel-event-attr (event key)
  (%tel-attr (telemetry-protocol:telemetry-event-attributes event) key))

(defun %tel-tool-span (spans call-id)
  (find-if (lambda (s)
             (and (equal "execute_tool"
                         (telemetry-protocol:telemetry-span-name s))
                  (equal call-id
                         (%tel-attr (telemetry-protocol:telemetry-span-attributes s)
                                    ai-agent-protocol/telemetry:+gen-ai-tool-call-id+))))
           spans))

(defun %tel-invoke-span (spans agent-name)
  (find-if (lambda (s)
             (and (equal "invoke_agent"
                         (telemetry-protocol:telemetry-span-name s))
                  (equal agent-name
                         (%tel-attr (telemetry-protocol:telemetry-span-attributes s)
                                    telemetry-protocol:+gen-ai-agent-name+))))
           spans))

(defun %tel-permission-metrics (effect)
  (remove-if-not
   (lambda (m)
     (and (equal ai-agent-protocol/telemetry:+permission-metric+
                 (telemetry-protocol:telemetry-metric-name m))
          (equal effect
                 (%tel-attr (telemetry-protocol:telemetry-metric-attributes m)
                            ai-agent-protocol/telemetry:+permission-effect+))))
   (telemetry-protocol:recorded-metrics telemetry-protocol:*telemetry-backend*)))

(deftest permission-decisions-are-span-events-and-counted
  (with-recording-agent-telemetry
    (with-agent-loop
      (let* ((ran '())
             (n (list 0))
             (responses
               (list (make-llm-response
                      :finish-reason :tool-use
                      :parts (list (%edit-call "c1" "src/a.lisp")
                                   (%edit-call "c2" "src/b.lisp")
                                   (%edit-call "c3" "secret/key.pem")))
                     (%text-response "done")))
             (agent (make-ai-agent
                     :name "coder"
                     :backend (make-mock-llm-backend
                               :handler (%counting-handler n responses))
                     :permissions (list '("edit" "*" :allow)
                                        '("edit" "src/*" :ask)
                                        (make-permission-rule
                                         "edit" "secret/*" :deny
                                         :feedback "No secrets.")))))
        (register-agent-tool
         agent
         (make-function-tool
          :name "edit"
          :description "edit"
          :permission-resources (lambda (args) (list (%path-of args)))
          :handler (lambda (args)
                     (declare (ignore args))
                     (push :edited ran)
                     "edited")))
        (let* ((run (run-ai-agent agent "go"))
               (c1 (find "c1" (agent-run-invocations run)
                         :key #'agent-invocation-id :test #'equal))
               (c2 (find "c2" (agent-run-invocations run)
                         :key #'agent-invocation-id :test #'equal))
               (c3 (find "c3" (agent-run-invocations run)
                         :key #'agent-invocation-id :test #'equal)))
          (ok (eq :approval (agent-run-finish-reason run)))
          (ok (eq :denied (agent-invocation-status c3)))
          (approve-invocation run c1)
          (deny-invocation run c2 :feedback "Keep b out of it.")
          (let ((run2 (resume-ai-agent run)))
            (ok (eq :stop (agent-run-finish-reason run2)))
            (ok (equal "done" (agent-run-text run2)))
            (ok (equal '(:edited) ran))
            (let* ((spans (telemetry-protocol:recorded-spans
                           telemetry-protocol:*telemetry-backend*))
                   (run-span (%tel-span spans "invoke_agent"))
                   (events (and run-span (%tel-events-named run-span "permission")))
                   (effects (sort (mapcar
                                   (lambda (e)
                                     (%tel-event-attr
                                      e ai-agent-protocol/telemetry:+permission-effect+))
                                   events)
                                  #'string<)))
              (ok run-span)
              (ok (equal '("ask" "ask" "forbid" "forbid" "permit") effects))
              (let ((c1-ask
                      (find-if (lambda (e)
                                 (and (equal "ask"
                                             (%tel-event-attr
                                              e ai-agent-protocol/telemetry:+permission-effect+))
                                      (equal "c1"
                                             (%tel-event-attr
                                              e ai-agent-protocol/telemetry:+gen-ai-tool-call-id+))))
                               events)))
                (ok c1-ask)
                (ok (equal "edit src/* ask"
                           (%tel-event-attr
                            c1-ask ai-agent-protocol/telemetry:+permission-rule+)))
                (ok (equal "src/a.lisp"
                           (%tel-event-attr
                            c1-ask ai-agent-protocol/telemetry:+permission-resources+)))
                (ok (equal "decision"
                           (%tel-event-attr
                            c1-ask ai-agent-protocol/telemetry:+permission-phase+))))
              (let ((c3-deny
                      (find-if (lambda (e)
                                 (and (equal "forbid"
                                             (%tel-event-attr
                                              e ai-agent-protocol/telemetry:+permission-effect+))
                                      (equal "c3"
                                             (%tel-event-attr
                                              e ai-agent-protocol/telemetry:+gen-ai-tool-call-id+))))
                               events)))
                (ok c3-deny)
                (ok (equal "edit secret/* deny"
                           (%tel-event-attr
                            c3-deny ai-agent-protocol/telemetry:+permission-rule+)))
                (ok (equal "policy"
                           (%tel-event-attr
                            c3-deny ai-agent-protocol/telemetry:+permission-by+)))
                (ok (equal "deny"
                           (%tel-event-attr
                            c3-deny ai-agent-protocol/telemetry:+permission-decision+))))
              (let ((c1-approve
                      (find-if (lambda (e)
                                 (and (equal "permit"
                                             (%tel-event-attr
                                              e ai-agent-protocol/telemetry:+permission-effect+))
                                      (equal "c1"
                                             (%tel-event-attr
                                              e ai-agent-protocol/telemetry:+gen-ai-tool-call-id+))))
                               events)))
                (ok c1-approve)
                (ok (equal "user"
                           (%tel-event-attr
                            c1-approve ai-agent-protocol/telemetry:+permission-by+)))
                (ok (equal "approval"
                           (%tel-event-attr
                            c1-approve ai-agent-protocol/telemetry:+permission-phase+))))
              (let ((c2-deny
                      (find-if (lambda (e)
                                 (and (equal "forbid"
                                             (%tel-event-attr
                                              e ai-agent-protocol/telemetry:+permission-effect+))
                                      (equal "c2"
                                             (%tel-event-attr
                                              e ai-agent-protocol/telemetry:+gen-ai-tool-call-id+))))
                               events)))
                (ok c2-deny)
                (ok (equal "rejected"
                           (%tel-event-attr
                            c2-deny ai-agent-protocol/telemetry:+permission-decision+)))
                (ok (equal "user"
                           (%tel-event-attr
                            c2-deny ai-agent-protocol/telemetry:+permission-by+))))
              (ok (= 2 (length (%tel-permission-metrics "ask"))))
              (ok (= 1 (length (%tel-permission-metrics "permit"))))
              (ok (= 2 (length (%tel-permission-metrics "forbid"))))
              (dolist (m (append (%tel-permission-metrics "ask")
                                 (%tel-permission-metrics "permit")
                                 (%tel-permission-metrics "forbid")))
                (ok (eql 1 (telemetry-protocol:telemetry-metric-value m)))
                (ok (equal "edit"
                           (%tel-attr (telemetry-protocol:telemetry-metric-attributes m)
                                      telemetry-protocol:+gen-ai-tool-name+))))
              (let ((t1 (%tel-tool-span spans "c1"))
                    (t2 (%tel-tool-span spans "c2"))
                    (t3 (%tel-tool-span spans "c3")))
                (ok t1)
                (ok t2)
                (ok t3)
                (ok (eq :ok (telemetry-protocol:telemetry-span-status t1)))
                (ok (eq :error (telemetry-protocol:telemetry-span-status t2)))
                (ok (eq :error (telemetry-protocol:telemetry-span-status t3)))
                (ok (equal "permission_denied" (%tel-span-attr t2 "error.type")))
                (ok (equal "permission_denied" (%tel-span-attr t3 "error.type")))
                (ok (equal "edit" (%tel-span-attr t1 "gen_ai.tool.name")))
                (ok (equal "c1" (%tel-span-attr t1 "gen_ai.tool.call.id")))))))))))

(deftest run-span-records-retry-compaction-usage-and-cost
  (with-recording-agent-telemetry
    (with-agent-loop
      (let* ((calls 0)
             (usage (make-llm-usage :input-tokens 100 :output-tokens 50
                                    :total-tokens 150))
             (backend (make-mock-llm-backend
                       :models (list (make-llm-model-info
                                      :id "mock"
                                      :input-price 1.0d0
                                      :output-price 2.0d0))
                       :handler
                       (lambda (b turns &key &allow-other-keys)
                         (declare (ignore b turns))
                         (incf calls)
                         (case calls
                           (1 (make-llm-response
                               :finish-reason :tool-use
                               :usage usage
                               :parts (list (make-llm-tool-call-part
                                             :id "c1" :name "note" :arguments "{}"))))
                           (2 (error 'llm-transport-error :kind :reset))
                           (t (make-llm-response
                               :finish-reason :stop
                               :usage usage
                               :parts (list (make-llm-text-part :text "done"))))))))
             (mem (conversation-protocol:make-summary-memory
                   :backend (%summarizer) :tail-tokens 1))
             (agent (make-ai-agent
                     :name "x" :backend backend :session "conv-1"
                     :settings (make-agent-settings
                                :timeout 20
                                :extra (list :compaction mem :compact-at 1
                                             :retry-policy
                                             (make-retry-policy
                                              :base-delay 0 :max-delay 0))))))
        (define-agent-tool agent "note" (:description "note") (args)
          (declare (ignore args))
          "noted")
        (let* ((run (run-ai-agent agent (%history)))
               (spans (telemetry-protocol:recorded-spans
                       telemetry-protocol:*telemetry-backend*))
               (run-span (%tel-span spans "invoke_agent"))
               (retry (and run-span (%tel-event run-span "retry")))
               (compacted (and run-span (%tel-event run-span "compacted")))
               (cost (and run-span
                          (%tel-span-attr
                           run-span
                           ai-agent-protocol/telemetry:+gen-ai-usage-cost+))))
          (ok (eq :stop (agent-run-finish-reason run)))
          (ok (equal "done" (agent-run-text run)))
          (ok run-span)
          (ok (= 3 calls))
          (ok retry)
          (ok (equal "transient"
                     (%tel-event-attr retry "ai_agent.retry.reason")))
          (ok (eql 1 (%tel-event-attr retry "ai_agent.retry.attempt")))
          (ok compacted)
          (ok (equal "threshold"
                     (%tel-event-attr compacted "ai_agent.compacted.reason")))
          (ok (eql 2 (%tel-span-attr
                      run-span
                      ai-agent-protocol/telemetry:+gen-ai-agent-step+)))
          (ok (equal "stop"
                     (%tel-span-attr
                      run-span
                      telemetry-protocol:+gen-ai-response-finish-reasons+)))
          (ok (equal "conv-1"
                     (%tel-span-attr
                      run-span
                      telemetry-protocol:+gen-ai-conversation-id+)))
          (ok (eql 200
                   (%tel-span-attr
                    run-span
                    telemetry-protocol:+gen-ai-usage-input-tokens+)))
          (ok (eql 100
                   (%tel-span-attr
                    run-span
                    telemetry-protocol:+gen-ai-usage-output-tokens+)))
          (ok (numberp cost))
          (ok (< (abs (- cost 0.0004d0)) 1d-12)))))))

(deftest tool-content-is-off-by-default
  (with-recording-agent-telemetry
    (with-agent-loop
      (let* ((backend (make-mock-llm-backend
                       :handler (%one-shot-tools
                                 (list (make-llm-tool-call-part
                                        :id "c1" :name "secret"
                                        :arguments "{\"password\":\"hunter2\"}"))
                                 "done")))
             (agent (make-ai-agent :name "x" :backend backend)))
        (define-agent-tool agent "secret" (:description "secret") (args)
          (declare (ignore args))
          "token=abcd1234")
        (let* ((run (run-ai-agent agent "go"))
               (spans (telemetry-protocol:recorded-spans
                       telemetry-protocol:*telemetry-backend*))
               (tool (%tel-tool-span spans "c1")))
          (ok (eq :stop (agent-run-finish-reason run)))
          (ok tool)
          (ok (null (%tel-span-attr
                     tool
                     ai-agent-protocol/telemetry:+gen-ai-tool-call-arguments+)))
          (ok (null (%tel-span-attr
                     tool
                     ai-agent-protocol/telemetry:+gen-ai-tool-call-result+))))))))

(deftest tool-redaction-quoted-values
  (flet ((redact (s) (ai-agent-protocol/telemetry:redact-tool-content s)))
    (let ((expected "{\"password\":\"[REDACTED]\",\"n\":1}"))
      (ok (equal expected (redact "{\"password\":\"a\\\"tail\",\"n\":1}")))
      (ok (equal expected (redact "{\"password\":\"a\\\\\",\"n\":1}"))))
    (ok (equal (format nil "{\"password\":~C~% \"[REDACTED]\"}" #\Return)
               (redact (format nil "{\"password\":~C~% \"secret\"}" #\Return))))
    (ok (equal "password='[REDACTED]'" (redact "password='one\\'two'")))
    (ok (equal "password=\"[REDACTED]\"" (redact "password=\"unterminated\\\"tail")))))

(deftest tool-content-capture-redacts-and-caps
  (ok (equal "{\"password\":\"[REDACTED]\",\"max_tokens\":100}"
             (ai-agent-protocol/telemetry:redact-tool-content
              "{\"password\":\"hunter2\",\"max_tokens\":100}")))
  (ok (equal "Authorization: [REDACTED]"
             (ai-agent-protocol/telemetry:redact-tool-content
              "Authorization: Bearer abc.def")))
  (ok (equal "input_tokens=10"
             (ai-agent-protocol/telemetry:redact-tool-content
              "input_tokens=10")))
  (let ((telemetry-protocol:*telemetry-backend*
          (telemetry-protocol:make-recording-telemetry-backend))
        (telemetry-protocol:*tracer-provider* nil)
        (telemetry-protocol:*current-span* nil)
        (telemetry-protocol:*current-trace-id* nil)
        (ai-agent-protocol/telemetry:*capture-tool-content* t)
        (ai-agent-protocol/telemetry:*tool-content-size-limit* 60))
    (with-agent-loop
      (let* ((args "{\"password\":\"hunter2\",\"max_tokens\":100}")
             (result (concatenate 'string
                                  "ok token=abcd1234, " (make-string 200 :initial-element #\x)))
             (backend (make-mock-llm-backend
                       :handler (%one-shot-tools
                                 (list (make-llm-tool-call-part
                                        :id "c1" :name "secret"
                                        :arguments args))
                                 "done")))
             (agent (make-ai-agent :name "x" :backend backend)))
        (define-agent-tool agent "secret" (:description "secret") (args)
          (declare (ignore args))
          result)
        (let* ((run (run-ai-agent agent "go"))
               (spans (telemetry-protocol:recorded-spans
                       telemetry-protocol:*telemetry-backend*))
               (tool (%tel-tool-span spans "c1"))
               (seen-args (%tel-span-attr
                           tool
                           ai-agent-protocol/telemetry:+gen-ai-tool-call-arguments+))
               (seen-result (%tel-span-attr
                             tool
                             ai-agent-protocol/telemetry:+gen-ai-tool-call-result+)))
          (ok (eq :stop (agent-run-finish-reason run)))
          (ok tool)
          (ok (stringp seen-args))
          (ok (<= (length seen-args) 60))
          (ok (search "[REDACTED]" seen-args))
          (ok (search "max_tokens" seen-args))
          (ok (null (search "hunter2" seen-args)))
          (ok (stringp seen-result))
          (ok (<= (length seen-result) 60))
          (ok (search "[REDACTED]" seen-result))
          (ok (search "[truncated]" seen-result))
          (ok (null (search "abcd1234" seen-result))))))))

(deftest run-span-records-wrap-up
  (with-recording-agent-telemetry
    (with-agent-loop
      (let* ((backend (make-mock-llm-backend
                       :handler (%one-shot-tools
                                 (list (make-llm-tool-call-part
                                        :id "c1" :name "loop" :arguments "{}"))
                                 "summary")))
             (agent (make-ai-agent
                     :name "x" :backend backend
                     :settings (make-agent-settings :max-steps 1 :timeout 20))))
        (define-agent-tool agent "loop" (:description "loop") (args)
          (declare (ignore args))
          "again")
        (let* ((run (run-ai-agent agent "go"))
               (span (%tel-span (telemetry-protocol:recorded-spans
                                 telemetry-protocol:*telemetry-backend*)
                                "invoke_agent"))
               (wrap (%tel-event span "wrap-up")))
          (ok (eq :max-steps (agent-run-finish-reason run)))
          (ok wrap)
          (ok (eql 1 (%tel-event-attr wrap "ai_agent.step")))
          (ok (equal "max-steps"
                     (%tel-span-attr
                      span telemetry-protocol:+gen-ai-response-finish-reasons+))))))))

(deftest run-span-records-handoff
  (with-recording-agent-telemetry
    (with-agent-loop
      (let* ((specialist (make-ai-agent
                          :name "writer"
                          :backend (make-mock-llm-backend :prefix "draft: ")))
             (manager (make-ai-agent
                       :name "triage"
                       :backend (make-mock-llm-backend
                                 :handler (%one-shot-tools
                                           (list (make-llm-tool-call-part
                                                  :id "c1" :name "writer"
                                                  :arguments "{}"))
                                           "unused"))
                       :handoffs (list specialist)))
             (run (run-ai-agent manager "write"))
             (spans (telemetry-protocol:recorded-spans
                     telemetry-protocol:*telemetry-backend*))
             (span (%tel-span spans "invoke_agent"))
             (handoff (%tel-event span "handoff")))
        (ok (eq :stop (agent-run-finish-reason run)))
        (ok handoff)
        (ok (equal "triage" (%tel-event-attr handoff "ai_agent.handoff.from")))
        (ok (equal "writer" (%tel-event-attr handoff "ai_agent.handoff.to")))
        (ok (equal "writer"
                   (%tel-span-attr span telemetry-protocol:+gen-ai-agent-name+)))))))

(deftest run-span-records-subagent-and-waiting
  (with-recording-agent-telemetry
    (with-agent-loop
      (let* ((helper (make-ai-agent :name "helper" :backend (%slow-echo 0.05)))
             (parent (make-ai-agent
                      :name "lead"
                      :backend (%parent-backend #'%one-spawn-plan)
                      :tools (list (make-subagent-tool (list helper)))))
             (run (run-ai-agent parent "go"))
             (spans (telemetry-protocol:recorded-spans
                     telemetry-protocol:*telemetry-backend*))
             (parent-span (%tel-invoke-span spans "lead"))
             (child-span (%tel-invoke-span spans "helper"))
             (tool (%tel-tool-span spans "c1"))
             (started (and parent-span (%tel-event parent-span "subagent")))
             (waiting (and parent-span (%tel-event parent-span "waiting"))))
        (ok (eq :stop (agent-run-finish-reason run)))
        (ok parent-span)
        (ok child-span)
        (ok tool)
        (ok started)
        (ok (equal "sub-1" (%tel-event-attr started "ai_agent.subagent.id")))
        (ok (equal "helper" (%tel-event-attr started "ai_agent.subagent.name")))
        (ok waiting)
        (ok (eql 1 (%tel-event-attr waiting "ai_agent.waiting.count")))
        (ok (equal "sub-1" (%tel-event-attr waiting "ai_agent.waiting.ids")))
        (ok (equal (telemetry-protocol:telemetry-span-id tool)
                   (telemetry-protocol:telemetry-span-parent-id child-span)))
        (ok (equal "c1"
                   (%tel-span-attr
                    child-span
                    ai-agent-protocol/telemetry:+gen-ai-tool-call-id+)))))))

;;; #105: a continued run is audited like the first one
(defun %continued-run-spans (second-reply)
  "Run an agent, then continue the run with a model answer SECOND-REPLY.
→ (values INVOKE-AGENT-SPANS SECOND-RESULT), the spans in start order."
  (with-agent-loop
    (let* ((agent (make-ai-agent
                   :name "chat" :session "conv-1"
                   :backend (make-mock-llm-backend
                             :handler (%scripted
                                       (make-llm-response
                                        :finish-reason :stop
                                        :usage (make-llm-usage :input-tokens 10 :output-tokens 1)
                                        :parts (list (make-llm-text-part :text "hi")))
                                       second-reply
                                       (%resp "done")))
                   :permissions '(("wipe" "*" :deny))
                   :tools (list (make-function-tool
                                 :name "wipe"
                                 :handler (lambda (args) (declare (ignore args)) "gone")))
                   :settings (make-agent-settings :timeout 10)))
           (run (run-ai-agent agent "hello"))
           (first-spans (%invoke-agent-spans))
           (result (handler-case (continue-ai-agent run "more")
                     (error (c) c))))
      (values (append first-spans
                      (set-difference (%invoke-agent-spans) first-spans))
              result))))

(defun %invoke-agent-spans ()
  (remove "invoke_agent"
          (telemetry-protocol:recorded-spans telemetry-protocol:*telemetry-backend*)
          :key #'telemetry-protocol:telemetry-span-name :test-not #'equal))

(deftest a-continued-run-has-its-own-span-and-audit-events
  (with-recording-agent-telemetry
    (let* ((spans (%continued-run-spans
                   (make-llm-response
                    :finish-reason :tool-use
                    :usage (make-llm-usage :input-tokens 20 :output-tokens 2)
                    :parts (list (make-llm-tool-call-part :id "c1" :name "wipe"
                                                          :arguments "{}")))))
           (second (second spans)))
      (ok (= 2 (length spans)))
      (dolist (span spans)
        (ok (equal "conv-1" (%tel-span-attr
                             span telemetry-protocol:+gen-ai-conversation-id+)))
        (ok (equal "stop" (%tel-span-attr
                           span telemetry-protocol:+gen-ai-response-finish-reasons+))))
      (ok (eql 10 (%tel-span-attr (first spans)
                                  telemetry-protocol:+gen-ai-usage-input-tokens+)))
      (when second
        (ok (eql 20 (%tel-span-attr second
                                    telemetry-protocol:+gen-ai-usage-input-tokens+)))
        (ok (find "forbid" (%tel-events-named
                            second ai-agent-protocol/telemetry:+permission-event+)
                  :key (lambda (e)
                         (%tel-event-attr e ai-agent-protocol/telemetry:+permission-effect+))
                  :test #'equal))))))

(deftest a-failed-continue-is-in-the-audit-trail
  (with-recording-agent-telemetry
    (multiple-value-bind (spans result)
        (%continued-run-spans (lambda () (error 'llm-error :message "broken")))
      (ok (typep result 'llm-error))
      (ok (= 2 (length spans)))
      (ok (eq :error (and (second spans)
                          (telemetry-protocol:telemetry-span-status (second spans))))))))

(deftest continuing-a-paused-run-leaves-its-span-open
  (with-recording-agent-telemetry
    (with-agent-loop
      (let* ((agent (make-ai-agent
                     :name "x"
                     :backend (make-mock-llm-backend
                               :handler (%scripted (%call "c1" "ask" "{}") (%resp "done")))
                     :tools (list (make-function-tool
                                   :name "ask" :approval-required-p t
                                   :handler (lambda (args) (declare (ignore args)) "ok")))))
             (run (run-ai-agent agent "go")))
        (ok (signals (continue-ai-agent run "more") 'agent-error))
        (approve-invocation run (first (agent-run-pending run)))
        (resume-ai-agent run)
        (let ((spans (%invoke-agent-spans)))
          (ok (= 1 (length spans)))
          (ok (eq :ok (telemetry-protocol:telemetry-span-status (first spans)))))))))

;;; #115: the run wrappers replace the caller's callbacks and pass on the other
;;; keywords, however many of the two callbacks were given
(defun %one-callback-agent (&rest replies)
  (make-ai-agent :name "x"
                 :backend (make-mock-llm-backend :handler (apply #'%scripted replies))
                 :tools (list (make-function-tool
                               :name "ask" :approval-required-p t
                               :handler (lambda (args) (declare (ignore args)) "ok")))
                 :settings (make-agent-settings :timeout 10)))

(deftest a-run-takes-one-callback
  (with-recording-agent-telemetry
    (with-agent-loop
      (let ((run nil) (failure nil))
        (testing "only :callback, on a run and on the continued run"
          (run-ai-agent-async (%one-callback-agent (%resp "one") (%resp "two")) "go"
                              :callback (lambda (r) (setf run r)))
          (%drive-until eb el (lambda () run))
          (ok (equal "one" (agent-run-text run)))
          (let ((first-run run))
            (setf run nil)
            (continue-ai-agent-async first-run "more" :callback (lambda (r) (setf run r)))
            (%drive-until eb el (lambda () run))
            (ok (equal "two" (agent-run-text run)))))
        (testing "only :callback, on a resumed run"
          (setf run nil)
          (run-ai-agent-async (%one-callback-agent (%call "c1" "ask" "{}") (%resp "done")) "go"
                              :callback (lambda (r) (setf run r)))
          (%drive-until eb el (lambda () run))
          (let ((paused run))
            (approve-invocation paused (first (agent-run-pending paused)))
            (setf run nil)
            (resume-ai-agent-async paused :callback (lambda (r) (setf run r)))
            (%drive-until eb el (lambda () run))
            (ok (equal "done" (agent-run-text run)))))
        (testing "only :error-callback"
          (run-ai-agent-async
           (make-ai-agent :name "y"
                          :backend (make-mock-llm-backend
                                    :handler (lambda (&rest args)
                                               (declare (ignore args))
                                               (error "no model")))
                          :settings (make-agent-settings :timeout 10))
           "go" :error-callback (lambda (c) (setf failure c)))
          (%drive-until eb el (lambda () failure))
          (ok (typep failure 'error)))))))
