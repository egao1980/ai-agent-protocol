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

(defun %guarded (on-error fn)
  "FN, with an error in it handed to ON-ERROR: the event loop would drop it."
  (lambda (&rest args)
    (handler-case (apply fn args)
      (error (e) (funcall on-error e)))))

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

(defun %log-run (run level message &rest fields)
  "One log line about RUN at LEVEL (:INFO or :WARN), with its session and step.
No prompts, tool arguments, results or error texts: they are the user's data."
  (stack-log:with-context (:session (agent-run-session run) :step (agent-run-step run))
    (stack-log:log-record level "AI-AGENT-PROTOCOL" message fields)))

(defun %error-fields (condition)
  "Log fields that name CONDITION, a failed model call. Its text can hold the
prompt, so it stays out of the log (#122); the callbacks get the condition."
  (list* :error (type-of condition)
         (when (typep condition 'llm-http-error)
           (list :status (llm-http-error-status condition)))))

(defun %await (start-fn &key timeout)
  "Drive the bound loop until START-FN's callback/error-callback fires. After
TIMEOUT seconds signal AGENT-TIMEOUT; a run START-FN started (it returned the
handle) is canceled then. Callbacks that come later do nothing: they must not
stop the loop under another await (#99)."
  (multiple-value-bind (eb el) (%event-context)
    (let ((result nil)
          (err nil)
          (done nil)
          (timer nil))
      (flet ((finish (value condition)
               (unless done
                 (setf result value err condition done t)
                 (when timer (event:cancel eb timer))
                 (event:stop eb el))))
        (let ((started (funcall start-fn
                                (lambda (value) (finish value nil))
                                (lambda (c) (finish nil c)))))
          (when (and timeout (not done))
            (setf timer
                  (event:sleep*
                   eb el timeout
                   :callback (lambda ()
                               (setf timer nil)
                               (stack-log:warn "agent await timed out" :timeout timeout)
                               (finish nil (make-condition
                                            'agent-timeout
                                            :message "agent await timed out"))
                               (when (agent-run-handle-p started)
                                 (cancel-agent-run started)))))))
        (event:run eb el :stop-when-idle nil))
      (when err (error err))
      result)))

(defgeneric observe-agent-run (run kind payload)
  (:documentation "Extension point for optional instrumentation of a run.
%EMIT calls it for every run event (KIND PAYLOAD as ON-EVENT; AGENT-EVENT-KINDS
lists them), and permission checks call it with :PERMISSION-DECISION for the
initial decision on each invocation. Specialize KIND with EQL. The default
method does nothing.")
  (:method (run kind payload)
    (declare (ignore run kind payload))
    nil))

(defun %emit (run kind payload)
  (%check-event-kind kind)
  (observe-agent-run run kind payload)
  (when (and (eq kind :part) (agent-run-on-part run))
    (funcall (agent-run-on-part run) payload))
  (when (agent-run-on-event run)
    (funcall (agent-run-on-event run) kind payload)))

;;; --- driving a run ---
;;; A RUN / RESUME / CONTINUE call drives its run over many loop callbacks. The
;;; event loop drops what a callback signals, so each callback of the run goes
;;; through %ON-RUN: an error in it (an :ON-EVENT function's, most often) fails
;;; the run through its error callback, at once and whatever the hop (#91).

(defstruct run-drive
  "One RUN / RESUME / CONTINUE call. LIVE-P until its callback or error callback
ran; FAIL is that error callback."
  (live-p t)
  fail)

(defun %begin-drive (run callback error-callback)
  "Start a RUN-DRIVE of RUN, which replaces any earlier one. → (values OK ERR):
CALLBACK and ERROR-CALLBACK such that only the first call of either counts. A
failure takes RUN's background subagents with it."
  (let ((drive (make-run-drive))
        (old (%agent-run-drive run)))
    (when old
      (setf (run-drive-live-p old) nil))
    (flet ((settle ()
             (when (run-drive-live-p drive)
               (setf (run-drive-live-p drive) nil)
               t)))
      (let ((ok (lambda (value)
                  (when (settle)
                    (when callback (funcall callback value)))))
            (err (lambda (condition)
                   (when (settle)
                     (%log-run run :warn "agent run failed" :error (type-of condition))
                     (setf (agent-run-waiter run) nil)
                     (%cancel-nested-agents run)
                     (%cancel-subagents run)
                     (funcall (or error-callback #'error) condition)))))
        (%keep-permission-policy run)
        (setf (run-drive-fail drive) err
              (agent-run-waiter run) nil
              (%agent-run-drive run) drive)
        (values ok err)))))

(defun %call-driving (drive thunk)
  "Call THUNK; an error in it fails DRIVE's run. With no live DRIVE to fail (the
error came from the caller's own callback) it is signalled on."
  (handler-case (funcall thunk)
    (error (e)
      (if (and drive (run-drive-live-p drive))
          (funcall (run-drive-fail drive) e)
          (error e)))))

(defun %on-run (run fn &key always)
  "FN as a loop callback of RUN's current drive: an error in it fails the run.
Dropped once that drive has ended, unless ALWAYS."
  (let ((drive (%agent-run-drive run)))
    (lambda (&rest args)
      (when (or always (null drive) (run-drive-live-p drive))
        (%call-driving drive (lambda () (apply fn args)))))))
