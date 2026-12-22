;;;; Telemetry audit trail demo (ai-agent-protocol 0.25.0, #60).
;;;;
;;;;   cl-repo run -- sbcl --non-interactive --no-userinit \
;;;;     --eval '(require "asdf")' --eval '(load "scripts/telemetry-demo.lisp")'
;;;;
;;;; Runs a mock agent with an ask, a rule denial, a retry and usage/cost,
;;;; then prints the invoke_agent / execute_tool spans, permission events,
;;;; the permission counter and the redacted, capped tool content.

(setf *debugger-hook*
      (lambda (c h)
        (declare (ignore h))
        (format *error-output* "~&DEMO FAIL: ~A~%" c)
        (uiop:print-backtrace :condition c :stream *error-output*)
        (uiop:quit 1)))

(asdf:load-system "ai-agent-protocol")
(asdf:load-system "event-backend-libuv")
(asdf:load-system "ai-agent-protocol/telemetry")

(defpackage #:telemetry-demo
  (:use #:cl #:ai-agent-protocol #:llm-protocol #:telemetry-protocol)
  (:local-nicknames (#:ev #:event-protocol)
                    (#:uv #:event-backend-libuv)
                    (#:tel #:ai-agent-protocol/telemetry)))
(in-package #:telemetry-demo)

(defun %attr (attrs key)
  (loop for (k v) on attrs by #'cddr
        when (equal k key) return v))

(defun %json-string (args key)
  (let* ((marker (concatenate 'string "\"" key "\":\""))
         (start (search marker args)))
    (when start
      (let* ((s (+ start (length marker)))
             (e (position #\" args :start s)))
        (and e (subseq args s e))))))

(defun %show-span (span)
  (format t "~&~a [~(~a~)] id=~a parent=~a~%"
          (telemetry-span-name span)
          (telemetry-span-status span)
          (telemetry-span-id span)
          (or (telemetry-span-parent-id span) "-"))
  (dolist (key (list "gen_ai.agent.name" "gen_ai.conversation.id"
                     "gen_ai.agent.step" "gen_ai.response.finish_reasons"
                     "gen_ai.usage.input_tokens" "gen_ai.usage.output_tokens"
                     "gen_ai.usage.cost" "gen_ai.tool.name"
                     "gen_ai.tool.call.id" "error.type"
                     "gen_ai.tool.call.arguments" "gen_ai.tool.call.result"))
    (let ((v (%attr (telemetry-span-attributes span) key)))
      (when v (format t "    ~a = ~s~%" key v))))
  (dolist (ev (reverse (telemetry-span-events span)))
    (format t "    event ~a~@[ ~s~]~%"
            (telemetry-event-name ev)
            (let ((attrs (telemetry-event-attributes ev)))
              (when attrs (list attrs))))))

(defun run-demo ()
  (let ((telemetry-protocol:*telemetry-backend*
          (telemetry-protocol:make-recording-telemetry-backend))
        (telemetry-protocol:*tracer-provider* nil)
        (telemetry-protocol:*current-span* nil)
        (telemetry-protocol:*current-trace-id* nil)
        (tel:*capture-tool-content* t)
        (tel:*tool-content-size-limit* 120))
    (let* ((n 0)
           (backend
             (make-mock-llm-backend
              :models (list (make-llm-model-info :id "mock"
                                                 :input-price 1.0d0
                                                 :output-price 2.0d0))
              :handler
              (lambda (b turns &key &allow-other-keys)
                (declare (ignore b turns))
                (incf n)
                (case n
                  (1 (make-llm-response
                      :finish-reason :tool-use
                      :usage (make-llm-usage :input-tokens 100
                                             :output-tokens 20
                                             :total-tokens 120)
                      :parts (list
                              (make-llm-tool-call-part
                               :id "c1" :name "edit"
                               :arguments "{\"path\":\"src/a.lisp\",\"password\":\"hunter2\"}")
                              (make-llm-tool-call-part
                               :id "c2" :name "bash"
                               :arguments "{\"command\":\"rm -rf /\"}"))))
                  (2 (error 'llm-transport-error :kind :reset))
                  (t (make-llm-response
                      :finish-reason :stop
                      :usage (make-llm-usage :input-tokens 120
                                             :output-tokens 30
                                             :total-tokens 150)
                      :parts (list (make-llm-text-part :text "Done editing."))))))))
           (agent
             (make-ai-agent
              :name "coder" :backend backend :session "demo-chat"
              :permissions (list '("edit" "src/*" :ask)
                                 '("bash" "rm *" :deny :feedback "No rm."))
              :settings (make-agent-settings
                         :timeout 20
                         :extra (list :retry-policy
                                      (llm-protocol:make-retry-policy
                                       :base-delay 0 :max-delay 0))))))
      (register-agent-tool
       agent
       (make-function-tool
        :name "edit" :description "edit a file"
        :permission-resources (lambda (args)
                                (list (or (%json-string args "path") "*")))
        :handler (lambda (args)
                   (format nil "edited ~a (token=abcd1234)"
                           (or (%json-string args "path") "?")))))
      (register-agent-tool
       agent
       (make-function-tool
        :name "bash" :description "run shell"
        :permission-resources (lambda (args)
                                (list (or (%json-string args "command") "*")))
        :handler (lambda (args)
                   (format nil "ran ~a"
                           (or (%json-string args "command") "?")))))
      (let* ((eb (uv:make-libuv-backend))
             (el (ev:make-event-loop eb)))
        (ev:with-event-backend (eb)
          (ev:with-event-loop-var (el)
            (format t "~&== run 1: pause for approval ==~%")
            (let* ((run (run-ai-agent agent "edit src/a.lisp then clean up"))
                   (pending (find "c1" (agent-run-pending run)
                                  :key #'agent-invocation-id :test #'equal)))
              (format t "finish=~s pending=~s~%"
                      (agent-run-finish-reason run)
                      (mapcar #'agent-invocation-id (agent-run-pending run)))
              (when pending
                (format t "notice: ask without resource parser pauses on c1; approving~%")
                (approve-invocation run pending))
              (format t "== run 2: resume (retry happens, then done) ==~%")
              (let ((run2 (resume-ai-agent run)))
                (format t "finish=~s text=~s~%"
                        (agent-run-finish-reason run2)
                        (agent-run-text run2))))))
        (format t "~&== recorded spans ==~%")
        (dolist (span (reverse (recorded-spans telemetry-protocol:*telemetry-backend*)))
          (%show-span span))
        (format t "~&== permission counter ==~%")
        (dolist (m (reverse (recorded-metrics telemetry-protocol:*telemetry-backend*)))
          (format t "~a ~s -> ~a~%"
                  (telemetry-metric-name m)
                  (telemetry-metric-attributes m)
                  (telemetry-metric-value m)))
        t))))

(let ((ok (run-demo)))
  (format t "~&DEMO OK: ~a~%" ok)
  (uiop:quit 0))
