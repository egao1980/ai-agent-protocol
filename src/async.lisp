(in-package #:ai-agent-protocol)

;;; Protocol primitive = callback + cancel token (http send-async shape).
;;; Promises stay in a later facade. Sync = await on event-protocol.

(defun %event-context ()
  (let ((eb event:*event-backend*)
        (el event:*event-loop*))
    (unless (and eb el)
      (error 'agent-missing-loop
             :message "bind event-protocol:*event-backend* and *event-loop*"))
    (values eb el)))

(defvar *propagated-specials* nil
  "Context specials that follow work across every hop: captured where work is
scheduled (onto the loop, onto a worker, a timer or waiter) and rebound where
it runs. Optional modules push theirs at load; ai-agent-protocol/telemetry
pushes the telemetry-protocol context, so model-call spans join the run's
trace from a worker thread.")

(defvar *off-loop-specials* nil
  "Symbols captured on the owner thread and rebound around SUBMIT thunks.
   Push `http-protocol:*http-backend*` when generate uses HTTP.")

(defun %capture-bindings (symbols)
  (loop for s in symbols
        when (and (symbolp s) (boundp s))
          collect (cons s (symbol-value s))))

(defun %capture-off-loop-bindings ()
  (%capture-bindings (union *propagated-specials* *off-loop-specials*)))

(defun %rebinding (bindings fn)
  "FN wrapped to run with BINDINGS (an alist) rebound; FN itself when none."
  (if (and bindings fn)
      (lambda (&rest args)
        (progv (mapcar #'car bindings) (mapcar #'cdr bindings)
          (apply fn args)))
      fn))

(defun %in-context (fn)
  "FN closed over the current *PROPAGATED-SPECIALS* values: run it later, on
any thread, in the context it was scheduled from."
  (%rebinding (%capture-bindings *propagated-specials*) fn))

(defun %call-on-loop (fn)
  "Schedule FN on the bound loop (safe from another thread), in the
caller's context (*PROPAGATED-SPECIALS*)."
  (multiple-value-bind (eb el) (%event-context)
    (event:wake-call eb el (%in-context fn))
    nil))

(defun %off-loop (thunk callback error-callback)
  "Run THUNK on a worker; deliver the value/error on the event loop. THUNK
sees *PROPAGATED-SPECIALS* and *OFF-LOOP-SPECIALS* as here; the callbacks
see *PROPAGATED-SPECIALS* as here."
  (multiple-value-bind (eb el) (%event-context)
    (let ((bindings (%capture-off-loop-bindings))
          (context (%capture-bindings *propagated-specials*)))
      (event:submit eb el
                    (%rebinding bindings thunk)
                    :callback (%rebinding context callback)
                    :error-callback (%rebinding context error-callback)))
    nil))

(defun %await (start-fn &key timeout)
  "Drive the bound loop until START-FN's callback/error-callback fires."
  (multiple-value-bind (eb el) (%event-context)
    (let ((result nil)
          (err nil)
          (done nil))
      (funcall start-fn
               (lambda (value)
                 (setf result value done t)
                 (event:stop eb el))
               (lambda (c)
                 (setf err c done t)
                 (event:stop eb el)))
      (when timeout
        (event:sleep* eb el timeout
                      :callback (lambda ()
                                  (unless done
                                    (setf err (make-condition
                                               'agent-timeout
                                               :message "agent await timed out")
                                          done t)
                                    (event:stop eb el)))))
      (event:run eb el :stop-when-idle nil)
      (when err (error err))
      result)))

(defgeneric observe-agent-run (run kind payload)
  (:documentation "Extension point for optional instrumentation of a run.
%EMIT calls it for every run event (KIND PAYLOAD as ON-EVENT), and permission
checks call it with :PERMISSION-DECISION for the initial decision on each
invocation. The default method does nothing.")
  (:method (run kind payload)
    (declare (ignore run kind payload))
    nil))

(defun %emit (run kind payload)
  (observe-agent-run run kind payload)
  (when (and (eq kind :part) (agent-run-on-part run))
    (funcall (agent-run-on-part run) payload))
  (when (agent-run-on-event run)
    (funcall (agent-run-on-event run) kind payload)))
