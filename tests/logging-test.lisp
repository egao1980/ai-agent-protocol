(in-package #:ai-agent-protocol/tests)

;;; #107: one log line per major branch of a run, with its session and step.

(defun %call-logging (thunk)
  "Call THUNK with a log of its own. → the log's lines."
  (let ((out (make-string-output-stream)))
    (let ((stack-log:*log-backend* (stack-log:make-stream-log-backend :stream out))
          (stack-log:*log-level* :info)
          (stack-log:*log-layout* :text))
      (funcall thunk))
    (uiop:split-string (string-right-trim '(#\Newline) (get-output-stream-string out))
                       :separator '(#\Newline))))

(defmacro %logging (&body body)
  `(%call-logging (lambda () ,@body)))

(defun %lines-with (lines &rest texts)
  "The LINES that have every one of TEXTS."
  (remove-if-not (lambda (line) (every (lambda (text) (search text line)) texts)) lines))

(defun %logged-agent (handler &rest args)
  (apply #'make-ai-agent :name "logged" :session "conv-1"
                         :backend (make-mock-llm-backend :handler handler)
                         :settings (make-agent-settings
                                    :timeout 10
                                    :extra (list :retry-policy (make-retry-policy
                                                                :base-delay 0 :max-delay 0)))
                         args))

(deftest a-run-logs-its-retry-and-its-failed-tool
  (let ((lines (with-agent-loop
                 (%logging
                   (run-ai-agent
                    (%logged-agent
                     (%scripted (lambda () (error 'llm-transport-error :kind :reset))
                                (%call "c1" "save" "{\"key\":\"hunter2\"}")
                                (%resp "done"))
                     :tools (list (make-function-tool
                                   :name "save"
                                   :handler (lambda (args) (error "cannot save ~a" args)))))
                    "go")))))
    (ok (= 4 (length lines)))
    (ok (= 4 (length (%lines-with lines "session=conv-1" "step="))))
    (ok (= 1 (length (%lines-with lines "INFO" "agent run started" "agent=logged"))))
    (ok (= 1 (length (%lines-with lines "WARN" "model call failed, retrying"
                                  "attempt=1" "step=1"))))
    (ok (= 1 (length (%lines-with lines "WARN" "tool failed" "tool=save" "call=c1"))))
    (ok (= 1 (length (%lines-with lines "INFO" "agent run finished" "reason=STOP" "step=2"))))
    (ok (null (%lines-with lines "hunter2")) "no tool arguments")))

(deftest a-failed-run-is-logged
  (let ((lines (with-agent-loop
                 (%logging
                   (ok (signals (run-ai-agent
                                 (%logged-agent
                                  (lambda (b turns &key &allow-other-keys)
                                    (declare (ignore b turns))
                                    (error 'llm-not-found :status 404 :message "no such model")))
                                 "go")
                                'llm-not-found))))))
    (ok (= 1 (length (%lines-with lines "WARN" "model call failed, giving up"
                                  "error=LLM-NOT-FOUND" "status=404"))))
    ;; #122: the text of a provider error can hold the prompt.
    (ok (null (%lines-with lines "no such model")))
    (ok (= 1 (length (%lines-with lines "WARN" "agent run failed" "session=conv-1"))))))

(deftest every-log-line-names-the-library
  ;; #113: the logger is the library, whatever *PACKAGE* is when a run logs
  (let ((lines (with-agent-loop
                 (%logging
                   (let ((*package* (find-package '#:common-lisp-user)))
                     (run-ai-agent
                      (%logged-agent
                       (%scripted (lambda () (error 'llm-transport-error :kind :reset))
                                  (%resp "done")))
                      "go"))))))
    (ok (= 3 (length lines)))
    (ok (= 1 (length (%lines-with lines "WARN AI-AGENT-PROTOCOL - model call failed, retrying"))))
    (ok (= 3 (length (%lines-with lines " AI-AGENT-PROTOCOL - "))))))

(deftest a-timed-out-run-is-logged
  (let ((lines (with-agent-loop
                 (%logging
                   (ok (signals (run-ai-agent
                                 (%logged-agent
                                  (lambda (b turns &key &allow-other-keys)
                                    (declare (ignore b turns))
                                    (sleep 0.3)
                                    (%resp "late")))
                                 "go" :settings (make-agent-settings :timeout 0.05))
                           'agent-timeout))))))
    (ok (= 1 (length (%lines-with lines "WARN" "timed out" "timeout=0.05"))))))

(deftest a-failed-subagent-is-logged
  (let ((lines (with-agent-loop
                 (%logging
                   (run-ai-agent
                    (%logged-agent
                     (lambda (b turns &key &allow-other-keys)
                       (declare (ignore b))
                       (%one-spawn-plan turns (length (%reports turns))))
                     :tools (list (make-subagent-tool
                                   (list (make-ai-agent
                                          :name "helper"
                                          :backend (make-mock-llm-backend
                                                    :handler (lambda (b turns &key &allow-other-keys)
                                                               (declare (ignore b turns))
                                                               (error 'llm-error :message "down"))))))))
                    "go")))))
    (ok (= 1 (length (%lines-with lines "WARN" "subagent failed" "subagent=sub-1"
                                  "session=conv-1"))))))
