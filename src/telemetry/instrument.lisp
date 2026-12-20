(in-package #:ai-agent-protocol/telemetry)

;;; Thin consumer instrumentation. New files only — do not touch src/loop.lisp.
;;; One invoke_agent span per run (RUN-AI-AGENT-ASYNC, so subagent runs and
;;; agent-as-tool runs too), ended from the run's callbacks. The telemetry
;;; context rides *PROPAGATED-SPECIALS* across loop and worker hops, so
;;; model-call spans (llm-protocol/telemetry) and tool spans are children of
;;; the run's span on any thread, with a LET-bound backend too (#59).

(dolist (s '(*telemetry-backend* *tracer-provider* *redaction-policy*
             *current-span* *current-trace-id* *telemetry-attributes*))
  (pushnew s *propagated-specials*))

(defmacro %with-current-span ((span) &body body)
  `(let ((*current-span* ,span)
         (*current-trace-id* (telemetry-span-trace-id ,span)))
     ,@body))

(defmethod run-ai-agent-async :around ((agent ai-agent) turns
                                       &rest args &key callback error-callback
                                       &allow-other-keys)
  (let* ((be *telemetry-backend*)
         (span (start-span be "invoke_agent")))
    (instrument-gen-ai-span
     span
     :operation-name "invoke_agent"
     :agent-name (ai-agent-name agent)
     :request-model (let ((b (ai-agent-backend agent)))
                      (and b (backend-model b)))
     :backend be)
    (flet ((finish (ok)
             (unless (telemetry-span-ended-p span)
               (end-span be span :status (if ok :ok :error)))))
      (let ((started nil))
        (unwind-protect
             (multiple-value-prog1
                 (%with-current-span (span)
                   (apply #'call-next-method agent turns
                          :callback (lambda (run)
                                      (finish t)
                                      (when callback (funcall callback run)))
                          :error-callback (lambda (c)
                                            (record-span-exception be span c)
                                            (finish nil)
                                            (funcall (or error-callback #'error) c))
                          args))
               (setf started t))
          ;; The run never started (e.g. no event loop bound).
          (unless started (finish nil)))))))

(defmethod invoke-tool-async :around (source name arguments
                                      &key context callback error-callback)
  (let* ((be *telemetry-backend*)
         (span (start-span be "execute_tool")))
    (instrument-gen-ai-span
     span
     :operation-name "execute_tool"
     :tool-name (if (stringp name) name (princ-to-string name))
     :backend be)
    (flet ((finish (ok)
             (unless (telemetry-span-ended-p span)
               (end-span be span :status (if ok :ok :error)))))
      ;; Bound while the tool starts: a worker thunk, a subagent run and
      ;; their callbacks capture it.
      (%with-current-span (span)
        (call-next-method
         source name arguments
         :context context
         :callback (lambda (result)
                     (unwind-protect
                          (when callback (funcall callback result))
                       (finish t)))
         :error-callback (lambda (c)
                           (record-span-exception be span c)
                           (unwind-protect
                                (when error-callback (funcall error-callback c))
                             (finish nil))))))))
