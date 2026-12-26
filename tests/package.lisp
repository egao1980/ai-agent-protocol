(defpackage #:ai-agent-protocol/tests
  (:use #:cl #:rove #:ai-agent-protocol #:llm-protocol)
  (:import-from #:rove-fixtures #:deffixture #:yield #:with-fixture #:with-fixtures))

(in-package #:ai-agent-protocol/tests)

(defmacro with-agent-loop (&body body)
  "Run BODY on a fresh event loop, which is closed after it (its worker threads end)."
  `(let* ((eb (event-backend-libuv:make-libuv-backend))
          (el (event-protocol:make-event-loop eb)))
     (unwind-protect
          (event-protocol:with-event-backend (eb)
            (event-protocol:with-event-loop-var (el)
              ,@body))
       (event-protocol:close-event-loop eb el))))

(defun %compact-now (run &rest args)
  "COMPACT-AGENT-RUN with ARGS, driving the loop until it is done. → the callback's value."
  (let ((eb event-protocol:*event-backend*)
        (el event-protocol:*event-loop*)
        (did :unset))
    (flet ((finish (value)
             (setf did value)
             (event-protocol:stop eb el)))
      (apply #'compact-agent-run run :callback #'finish :error-callback #'finish args)
      (event-protocol:run eb el :stop-when-idle nil))
    did))
