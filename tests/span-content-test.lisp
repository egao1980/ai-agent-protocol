(in-package #:ai-agent-protocol/tests)

;;; #122: an error message can hold the prompt, or a tool's arguments or
;;; result. Without content capture it is in no span, event, metric or log.

(defparameter *private*
  (format nil "PRIVATE-7731 password=hunter2, ~a" (make-string 200 :initial-element #\x))
  "Text of the user that telemetry may not hold.")

(define-condition private-fatal-error (error)
  ()
  (:report (lambda (c s) (declare (ignore c)) (format s "fatal: ~a" *private*))))

(defmethod tool-failure-kind ((c private-fatal-error))
  :fatal)

(defclass half-stream-backend (mock-llm-backend)
  ()
  (:documentation "Streams one part, then fails with the prompt in the message."))

(defmethod stream-generate ((backend half-stream-backend) turns &key on-part &allow-other-keys)
  (declare (ignore turns))
  (when on-part
    (funcall on-part (make-llm-text-part :text "half an ")))
  (error 'llm-http-error :status 400 :message (format nil "bad prompt: ~a" *private*)))

(defclass thread-source ()
  ()
  (:documentation "Its one tool fails on a thread that has no binding of the caller."))

(defmethod invoke-tool-async ((source thread-source) name arguments
                              &key context callback error-callback)
  (declare (ignore name arguments context callback))
  (bordeaux-threads:make-thread
   (lambda ()
     (funcall error-callback
              (make-condition 'simple-error :format-control "remote: ~a"
                                            :format-arguments (list *private*))))))

(defun %private-model-error (b turns &key &allow-other-keys)
  (declare (ignore b turns))
  (error 'llm-http-error :status 400 :message (format nil "bad prompt: ~a" *private*)))

(defun %private-tool (&key (name "save") (fail (lambda (args) (error "cannot save ~a" args))))
  (make-function-tool :name name :handler fail))

(defun %private-call (&optional (name "save"))
  (%call "c1" name (format nil "{\"text\":\"~a\"}" *private*)))

(defun %run-private (handler &rest args)
  (handler-case (run-ai-agent (apply #'%logged-agent handler args) *private*)
    (error (c) c)))

(defun %private-scenario (name)
  "Run the failure NAME. → the run, or the condition it ended with."
  (ecase name
    (:model (%run-private #'%private-model-error))
    (:model-retried
     (%run-private (%scripted (lambda ()
                                (error 'llm-overloaded
                                       :status 529 :message (format nil "busy: ~a" *private*)))
                              (%resp "done"))))
    (:stream
     (handler-case
         (run-ai-agent (make-ai-agent :name "half" :backend (make-instance 'half-stream-backend)
                                      :settings (make-agent-settings :timeout 10))
                       *private*)
       (error (c) c)))
    (:tool-arguments
     (%run-private (%scripted (%private-call) (%resp "done")) :tools (list (%private-tool))))
    (:tool-result
     (%run-private (%scripted (%call "c1" "save" "{}") (%resp "done"))
                   :tools (list (%private-tool
                                 :fail (lambda (args)
                                         (declare (ignore args))
                                         (error "output was ~a" *private*))))))
    (:tool-fatal
     (%run-private (%scripted (%call "c1" "save" "{}") (%resp "done"))
                   :tools (list (%private-tool
                                 :fail (lambda (args)
                                         (declare (ignore args))
                                         (error 'private-fatal-error))))))
    (:tool-own-span
     (%run-private (%scripted (%call "c1" "save" "{}") (%resp "done"))
                   :tools (list (%private-tool
                                 :fail (lambda (args)
                                         (declare (ignore args))
                                         (telemetry-protocol:with-span ("db")
                                           (error "output was ~a" *private*)))))))
    (:tool-thread
     (bordeaux-threads:join-thread
      (invoke-tool-async (make-instance 'thread-source) "remote" "{}"
                         :error-callback #'identity)))
    (:nested-agent
     (%run-private (%scripted (%private-call "writer") (%resp "done"))
                   :tools (list (make-ai-agent
                                 :name "writer"
                                 :backend (make-mock-llm-backend
                                           :handler #'%private-model-error)))))
    (:subagent
     (%run-private (lambda (b turns &key &allow-other-keys)
                     (declare (ignore b))
                     (%one-spawn-plan turns (length (%reports turns))))
                   :tools (list (make-subagent-tool
                                 (list (make-ai-agent
                                        :name "helper"
                                        :backend (make-mock-llm-backend
                                                  :handler #'%private-model-error)))))))
    (:continued
     (let ((run (%run-private (%scripted (%resp "hi")
                                         (lambda () (%private-model-error nil nil))))))
       (handler-case (continue-ai-agent run *private*)
         (error (c) c))))
    (:observer
     (handler-case
         (run-ai-agent (%logged-agent (%scripted (%resp "hi"))) "go"
                       :on-event (lambda (kind payload)
                                   (declare (ignore kind payload))
                                   (error "observer: ~a" *private*)))
       (error (c) c)))))

(defun %recorded-texts ()
  "Every string the recording backend holds: names, attributes, events, metrics."
  (let ((backend telemetry-protocol:*telemetry-backend*))
    (flet ((texts (name attributes)
             (list* (princ-to-string name) (mapcar #'princ-to-string attributes))))
      (append
       (loop for span in (telemetry-protocol:recorded-spans backend)
             append (texts (telemetry-protocol:telemetry-span-name span)
                           (telemetry-protocol:telemetry-span-attributes span))
             collect (princ-to-string (telemetry-protocol:telemetry-span-status span))
             append (loop for event in (telemetry-protocol:telemetry-span-events span)
                          append (texts (telemetry-protocol:telemetry-event-name event)
                                        (telemetry-protocol:telemetry-event-attributes event))))
       (loop for metric in (telemetry-protocol:recorded-metrics backend)
             append (texts (telemetry-protocol:telemetry-metric-name metric)
                           (telemetry-protocol:telemetry-metric-attributes metric)))))))

(defun %private-texts (texts)
  (remove-if-not (lambda (text) (search "PRIVATE-7731" text)) texts))

(defun %error-spans ()
  (remove :error (%tel-spans)
          :key #'telemetry-protocol:telemetry-span-status :test-not #'eq))

(defun %exception-messages (spans)
  (loop for span in spans
        append (loop for event in (%tel-events-named span "exception")
                     for message = (%tel-event-attr event "exception.message")
                     when message collect message)))

(defun %set-global-content-capture (value)
  "Set *CAPTURE-LLM-CONTENT* outside any binding; a new thread sees the global value."
  (bordeaux-threads:join-thread
   (bordeaux-threads:make-thread (lambda () (setf *capture-llm-content* value)))))

(defparameter *private-scenarios*
  '(:model :model-retried :stream :tool-arguments :tool-result :tool-fatal
    :tool-own-span :tool-thread :nested-agent :subagent :continued :observer))

(deftest-parametrize no-error-text-without-content-capture
    ((scenario) :rows (mapcar #'list *private-scenarios*))
  (with-recording-agent-telemetry
    (let ((lines (%logging (with-agent-loop (%private-scenario scenario)))))
      (ok (%tel-spans))
      (ok (null (%private-texts (%recorded-texts))) "no span, event or metric has it")
      (ok (null (%private-texts lines)) "no log line has it")
      (unless (eq scenario :model-retried)
        (ok (%error-spans)))
      (ok (every (lambda (span)
                   (or (%tel-span-attr span telemetry-protocol:+error-type+)
                       (%tel-event span "exception")))
                 (%error-spans))
          "every failed span says what kind of error it was"))))

(deftest-parametrize a-binding-that-turns-capture-off-holds-on-every-thread
    ((scenario) :rows (mapcar #'list *private-scenarios*))
  (%set-global-content-capture t)
  (unwind-protect
       (with-recording-agent-telemetry
         (let ((*capture-llm-content* nil))
           (with-agent-loop (%private-scenario scenario)))
         (ok (%tel-spans))
         (ok (null (%private-texts (%recorded-texts)))))
    (%set-global-content-capture nil)))

(deftest tool-content-capture-does-not-record-error-messages
  (with-recording-agent-telemetry
    (let ((ai-agent-protocol/telemetry:*capture-tool-content* t))
      (with-agent-loop (%private-scenario :model)))
    (ok (null (%private-texts (%recorded-texts))) "the prompt is not tool content"))
  (with-recording-agent-telemetry
    (let ((ai-agent-protocol/telemetry:*capture-tool-content* t))
      (with-agent-loop (%private-scenario :tool-arguments)))
    (let ((tool (%tel-tool-span (%tel-spans) "c1")))
      (ok (search "PRIVATE-7731" (%tel-span-attr
                                  tool ai-agent-protocol/telemetry:+gen-ai-tool-call-arguments+)))
      (ok (null (%exception-messages (%tel-spans)))))))

(deftest-parametrize captured-error-messages-are-redacted-and-capped
    ((scenario span-name)
     (:model "invoke_agent")
     (:stream "invoke_agent")
     (:tool-result "execute_tool")
     (:tool-thread "execute_tool")
     (:nested-agent "execute_tool")
     (:continued "invoke_agent"))
  (with-recording-agent-telemetry
    (let ((*capture-llm-content* t)
          (ai-agent-protocol/telemetry:*tool-content-size-limit* 80))
      (with-agent-loop (%private-scenario scenario)))
    (let ((messages (%exception-messages
                     (remove span-name (%tel-spans)
                             :key #'telemetry-protocol:telemetry-span-name
                             :test-not #'equal))))
      (ok messages)
      (ok (every (lambda (m) (search "PRIVATE-7731 password=[REDACTED]" m)) messages))
      (ok (every (lambda (m) (<= (length m) 80)) messages)))))

(deftest a-program-that-wants-no-exception-messages-gets-none
  (with-recording-agent-telemetry
    (let ((*capture-llm-content* t)
          (telemetry-protocol:*record-exception-messages* nil))
      (with-agent-loop (%private-scenario :model)))
    (ok (null (%exception-messages (%tel-spans))))))

(deftest a-span-around-the-agent-keeps-the-general-default
  (with-recording-agent-telemetry
    (with-agent-loop
      (handler-case
          (telemetry-protocol:with-span ("request")
            (run-ai-agent (%logged-agent #'%private-model-error) "go"))
        (error (c) c)))
    (ok (equal '("request")
               (mapcar #'telemetry-protocol:telemetry-span-name
                       (remove-if-not (lambda (span) (%exception-messages (list span)))
                                      (%tel-spans)))))))

(deftest cache-write-tokens-have-the-new-attribute-name
  (with-recording-agent-telemetry
    (with-agent-loop
      (run-ai-agent
       (%logged-agent
        (%scripted (make-llm-response
                    :finish-reason :stop
                    :usage (make-llm-usage :input-tokens 10 :output-tokens 1
                                           :cache-read-tokens 3 :cache-write-tokens 7)
                    :parts (list (make-llm-text-part :text "hi")))))
       "go"))
    (let ((span (%tel-invoke-span (%tel-spans) "logged")))
      (ok (eql 7 (%tel-span-attr span "gen_ai.usage.cache_write.input_tokens")))
      (ok (eql 3 (%tel-span-attr span "gen_ai.usage.cache_read.input_tokens")))
      (ok (null (%tel-span-attr span "gen_ai.usage.cache_creation.input_tokens"))))))

(deftest-parametrize tool-content-redaction-keeps-its-cases
    ((text expected)
     ("{\"api_key\":\"k1\"}" "{\"api_key\":\"[REDACTED]\"}")
     ("apikey=k1&n=1" "apikey=[REDACTED]&n=1")
     ("{\"apikey\": \"k1\"}" "{\"apikey\": \"[REDACTED]\"}")
     ("SetCookie: a=b" "SetCookie: [REDACTED]")
     ("accessToken=t1, n=1" "accessToken=[REDACTED], n=1")
     ("max_tokens=10" "max_tokens=10")
     ;; The value on the line after its key, as YAML may have it.
     ((format nil "db:~%  password:~%    p1~%  port: 1")
      (format nil "db:~%  password:~%    [REDACTED]~%  port: 1"))
     ((format nil "password =~%'p1~%p2' n") (format nil "password =~%'[REDACTED]' n"))
     ((format nil "apikey~%: k1") (format nil "apikey~%: [REDACTED]"))
     ((format nil "max_tokens:~%  10") (format nil "max_tokens:~%  10")))
  (ok (equal expected (ai-agent-protocol/telemetry:redact-tool-content text))))

(deftest redaction-follows-the-policy-in-force
  (let ((telemetry-protocol:*redaction-policy*
          (telemetry-protocol:make-default-redaction-policy :patterns '("badge"))))
    (ok (equal "badge=[REDACTED], password=p"
               (ai-agent-protocol/telemetry:redact-tool-content "badge=7, password=p"))))
  (ok (equal "badge=[REDACTED], password=p"
             (ai-agent-protocol/telemetry:redact-tool-content "badge=7, password=p"
                                                              '("badge")))))

(deftest long-tool-content-is-redacted
  (flet ((redact (text) (ai-agent-protocol/telemetry:redact-tool-content text)))
    (testing "a value with many escapes"
      (ok (equal "{\"password\": \"[REDACTED]\"}"
                 (redact (format nil "{\"password\": \"~a\"}"
                                 (make-string 400000 :initial-element #\\))))))
    (testing "one long word"
      (let ((word (make-string 400000 :initial-element #\a)))
        (ok (equal word (redact word)))))))
