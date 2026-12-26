(in-package #:ai-agent-protocol/a2a)

;;; A2A handler is (lambda (agent message task &key) …) and mutates TASK.

(defun %waiting-message (run reason)
  "The status message of a RUN paused for REASON (:APPROVAL or :DEFERRED)."
  (a2a-protocol:make-a2a-message
   :role :agent
   :text (format nil "Waiting for ~:[the result of~;approval of~] ~{~a~^, ~}.~{ ~a.~}"
                 (eq reason :approval)
                 (mapcar #'agent-invocation-name (agent-run-pending run))
                 (remove nil (mapcar #'agent-invocation-ask-reason (agent-run-pending run))))))

(defun a2a-ai-agent-handler (ai-agent &key settings)
  "A2A-AGENT-HANDLER: run AI-AGENT on MESSAGE-TEXT and give the task the state
the run ended in: :COMPLETED with the reply as an artifact, :INPUT-REQUIRED with
a status message naming the calls a paused run waits for, or :CANCELED."
  (lambda (agent message task &key)
    (declare (ignore agent))
    (let* ((run (run-ai-agent ai-agent
                              (or (a2a-protocol:message-text message) "")
                              :settings settings))
           (reason (agent-run-finish-reason run)))
      (case reason
        ((:approval :deferred)
         (setf (a2a-protocol:a2a-task-status task)
               (a2a-protocol:make-task-status
                :input-required :message (%waiting-message run reason))))
        (:canceled
         (setf (a2a-protocol:a2a-task-state task) :canceled))
        (t
         (setf (a2a-protocol:a2a-task-state task) :completed
               (a2a-protocol:a2a-task-artifacts task)
               (list (a2a-protocol:make-a2a-artifact
                      :name (ai-agent-name ai-agent)
                      :parts (list (a2a-protocol:make-text-part
                                    (or (agent-run-text run) ""))))))))
      task)))
