(in-package #:ai-agent-protocol/tests)

(deftest a2a-handler-completes-task
  (with-agent-loop
    (let* ((ai (make-ai-agent :name "echo"
                              :backend (make-mock-llm-backend)))
           (handler (ai-agent-protocol/a2a:a2a-ai-agent-handler ai))
           (msg (a2a-protocol:make-a2a-message
                 :parts (list (a2a-protocol:make-text-part "hi"))))
           (task (a2a-protocol:make-a2a-task :id "task-1"))
           (out (funcall handler nil msg task)))
      (ok (eq :completed (a2a-protocol:a2a-task-state out)))
      (ok (search "echo: hi"
                  (a2a-protocol:a2a-part-text
                   (first (a2a-protocol:a2a-artifact-parts
                           (first (a2a-protocol:a2a-task-artifacts out))))))))))

;;; #101: the task's state is how the run ended
(defun %a2a-task-of (tool)
  "The task after the A2A handler ran an agent whose model calls TOOL."
  (funcall (ai-agent-protocol/a2a:a2a-ai-agent-handler
            (make-ai-agent :name "gated"
                           :backend (make-mock-llm-backend
                                     :handler (%scripted (%call "c1" "wipe-disk" "{}")
                                                         (%resp "done")))
                           :tools (list tool)))
           nil
           (a2a-protocol:make-a2a-message
            :parts (list (a2a-protocol:make-text-part "hi")))
           (a2a-protocol:make-a2a-task :id "task-1")))

(deftest-parametrize a2a-handler-paused-run-is-input-required
    ((handler)
     ((lambda (args) (declare (ignore args)) "ok")) ; :approval
     (nil))                                         ; :deferred
  (with-agent-loop
    (let ((task (%a2a-task-of (make-function-tool :name "wipe-disk" :handler handler
                                                  :approval-required-p t))))
      (ok (eq :input-required (a2a-protocol:a2a-task-state task)))
      (ok (search "wipe-disk"
                  (a2a-protocol:message-text
                   (a2a-protocol:task-status-message (a2a-protocol:a2a-task-status task)))))
      (ok (null (a2a-protocol:a2a-task-artifacts task)) "no empty artifact"))))

(defclass canceling-tool (function-tool) ()
  (:documentation "Cancels the run that calls it."))

(defmethod invoke-tool-async :before ((tool canceling-tool) name arguments
                                      &key context &allow-other-keys)
  (declare (ignore name arguments))
  (cancel-agent-run (getf context :run)))

(deftest a2a-handler-canceled-run-is-canceled
  (with-agent-loop
    (let ((task (%a2a-task-of (make-instance 'canceling-tool
                                             :name "wipe-disk"
                                             :handler (lambda (args)
                                                        (declare (ignore args)) "ok")))))
      (ok (eq :canceled (a2a-protocol:a2a-task-state task))))))
