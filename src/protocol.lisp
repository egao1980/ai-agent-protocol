(in-package #:ai-agent-protocol)

(defgeneric list-agent-tools (source &key context)
  (:documentation "→ list of LLM-TOOL descriptors SOURCE exposes as a peer.
An AI-AGENT listed on another agent is one tool (its name), not a dump of
its internals. Owner-side flattening is COLLECT-RUN-TOOLS.")
  (:method ((source llm-tool) &key context)
    (declare (ignore context))
    (list source))
  (:method ((source list) &key context)
    (mapcan (lambda (s) (copy-list (list-agent-tools s :context context)))
            source))
  (:method ((source ai-agent) &key context)
    (declare (ignore context))
    (list (make-llm-tool :name (ai-agent-name source)
                         :description (or (ai-agent-instructions source) "")))))

(defgeneric collect-run-tools (agent &key context extra)
  (:documentation "Descriptors sent to GENERATE for a run of AGENT.
Specialize to filter/prefix/inject. EXTRA is appended to AGENT-TOOLS.")
  (:method ((agent ai-agent) &key context extra)
    (list-agent-tools (append (ai-agent-tools agent)
                              (ai-agent-handoffs agent)
                              (copy-list extra))
                      :context context)))

(defun %agent-session (agent &optional context session)
  (conversation:coerce-session
   (or session
       (and (consp context) (getf context :session))
       (ai-agent-session agent)
       (ai-agent-name agent))))

(defgeneric prepare-agent-turns (agent turns &key context)
  (:documentation "Normalize TURNS before the first GENERATE. :AROUND / subclass
to inject instructions or rewrite history. Bound MEMORY recalls first.")
  (:method ((agent ai-agent) turns &key context)
    (let* ((mem (ai-agent-memory agent))
           (incoming (coerce-turns turns))
           (ts (if mem
                   (conversation:recall mem incoming
                                        :session (%agent-session agent context))
                   incoming))
           (sys (ai-agent-instructions agent))
           (ts (if (and sys (plusp (length (string sys)))
                        (not (find :system ts :key #'llm-turn-role)))
                   (cons (system-turn sys) ts)
                   ts))
           (steer (ai-agent-steering agent)))
      (if steer
          (steer:apply-steering ts steer)
          ts))))

(defgeneric agent-approve-p (agent source name arguments &key context)
  (:documentation "T when AGENT wants HITL before SOURCE runs NAME.
Default: AGENT-PERMISSION is :ASK (permission rules, else
TOOL-NEEDS-APPROVAL-P on the source).")
  (:method ((agent ai-agent) source name arguments &key context)
    (eq :ask (agent-permission agent source name arguments :context context))))

(defgeneric tool-executable-p (source name &key context)
  (:documentation "T when SOURCE can execute NAME (has a handler).")
  (:method (source name &key context)
    (declare (ignore source name context))
    nil)
  (:method ((tool function-tool) name &key context)
    (declare (ignore context))
    (and (function-tool-handler tool)
         (equal name (llm-tool-name tool))))
  (:method ((agent ai-agent) name &key context)
    (declare (ignore context))
    (equal name (ai-agent-name agent))))

(defgeneric tool-needs-approval-p (source name arguments &key context)
  (:documentation "T when invoking NAME on SOURCE should pause for approve/deny.")
  (:method (source name arguments &key context)
    (declare (ignore source name arguments context))
    nil)
  (:method ((tool function-tool) name arguments &key context)
    (declare (ignore name arguments context))
    (function-tool-approval-required-p tool)))

(defun %nested-agent-done (run ok err)
  "RUN, an agent called as a tool, stopped: its text goes to OK. One that waits
for an approval or an external result, or was canceled, has no answer: that is a
TOOL-UNAVAILABLE for ERR (#100)."
  (flet ((unavailable (control &rest args)
           (funcall err (make-condition 'tool-unavailable
                                        :message (apply #'format nil control args)))))
    (let ((name (ai-agent-name (agent-run-agent run))))
      (case (agent-run-finish-reason run)
        ((:approval :deferred)
         ;; Nobody can resume it: its background subagents would run on.
         (%cancel-subagents run)
         (unavailable "agent ~a stopped to wait for ~{~a~^, ~}, which cannot be ~
                       approved or answered in a nested agent"
                      name (mapcar #'agent-invocation-name (agent-run-pending run))))
        (:canceled (unavailable "agent ~a was canceled" name))
        (t (funcall ok (or (agent-run-text run) "")))))))

(defun %tool-output (value)
  "A handler's VALUE as INVOKE-TOOL-ASYNC reports it."
  ;; AGENT-TOOL-OUTPUT is in toolsets.lisp.
  (if (or (stringp value) (typep value 'agent-tool-output))
      value
      (princ-to-string value)))

(defgeneric invoke-tool-async (source name arguments &key context callback
                               error-callback)
  (:documentation "Async primitive. CALLBACK gets a string (or already-stringified
result). ERROR-CALLBACK gets a condition. Returns a cancel token or NIL.
Sync handlers run off the event loop. An AI-AGENT source runs as a subagent.")
  (:method (source name arguments &key context callback error-callback)
    (declare (ignore arguments context callback))
    (let ((cb (or error-callback #'error)))
      (%call-on-loop
       (lambda ()
         (funcall cb (make-condition 'agent-unknown-tool-error :name name
                                     :message (format nil "no invoke for ~s on ~s"
                                                      name source)))))
      nil))
  (:method ((tool function-tool) name arguments &key context callback
            error-callback)
    (declare (ignore context))
    (let ((ok (or callback (lambda (v) (declare (ignore v)))))
          (err (or error-callback #'error))
          (fn (function-tool-handler tool)))
      (cond
        ((not (equal name (llm-tool-name tool)))
         (%call-on-loop
          (lambda ()
            (funcall err (make-condition 'agent-unknown-tool-error :name name))))
         nil)
        ((null fn)
         (%call-on-loop
          (lambda ()
            (funcall err (make-condition 'agent-error
                                         :message (format nil "tool ~s has no handler"
                                                          name)))))
         nil)
        ((function-tool-async-p tool)
         (funcall fn arguments ok err)
         nil)
        (t
         (%off-loop
          (lambda ()
            (%tool-output (funcall fn arguments)))
          ok err)))))
  (:method ((child ai-agent) name arguments &key context callback error-callback)
    (declare (ignore context))
    (let ((ok (or callback (lambda (v) (declare (ignore v)))))
          (err (or error-callback #'error)))
      (cond
        ((not (equal name (ai-agent-name child)))
         (%call-on-loop
          (lambda ()
            (funcall err (make-condition 'agent-unknown-tool-error :name name))))
         nil)
        (t
         (let ((*inherited-permission-policies*
                 (%run-permission-policies (%context-get context :run))))
           (run-ai-agent-async
            child
            (if (and (stringp arguments) (plusp (length arguments)))
                arguments
                (or arguments ""))
            :callback (lambda (nested) (%nested-agent-done nested ok err))
            :error-callback err)))))))

(defgeneric invoke-tool (source name arguments &key context)
  (:documentation "Await INVOKE-TOOL-ASYNC. Requires a bound event loop.")
  (:method (source name arguments &key context)
    (%await (lambda (ok err)
              (invoke-tool-async source name arguments
                                 :context context
                                 :callback ok
                                 :error-callback err)))))

(defgeneric cancel-agent-run (handle)
  (:documentation "Cancel an in-flight RUN-AI-AGENT-ASYNC handle. Background
subagents the run started and agents it is running as tools are canceled too; a
run waiting for them finishes as :canceled. A run waiting for a generate (0.19.0)
or a retry backoff finishes as :canceled at once; the late parts and response of
that generate are dropped.")
  (:method ((handle agent-run-handle))
    (setf (agent-run-handle-canceled-p handle) t)
    (let ((run (agent-run-handle-run handle)))
      (when run
        (%cancel-nested-agents run)
        (%cancel-subagents run)))
    handle)
  (:method ((run agent-run))
    (cancel-agent-run (agent-run-handle run))))

(defgeneric coerce-agent-durability (durability)
  (:documentation "What :DURABILITY gives a run: NIL for NIL. ai-agent-protocol/durability adds
the method that takes a journal, a DURABLE-TASK, T or a plist; without it any
other value is an AGENT-ERROR.")
  (:method ((durability null)) nil))

(defmethod no-applicable-method ((gf (eql #'coerce-agent-durability)) &rest args)
  (declare (ignore args))
  (error 'agent-error
         :message "load ai-agent-protocol/durability to use :durability"))

;;; The journal of a run. A run without durability has NIL here: nothing is
;;; replayed or recorded. ai-agent-protocol/durability has the other methods (#90).

(defgeneric durable-step-replayed (durability name &key idempotency-key)
  (:documentation "If step NAME/IDEMPOTENCY-KEY is journaled, consume it: (values T result).")
  (:method ((durability null) name &key idempotency-key)
    (declare (ignore name idempotency-key))
    (values nil nil)))

(defgeneric record-durable-step (durability name result &key idempotency-key)
  (:documentation "Journal RESULT as a completed step. → the recorded value.")
  (:method ((durability null) name result &key idempotency-key)
    (declare (ignore name idempotency-key))
    result))

(defgeneric durable-wait-input (durability &key prompt)
  (:documentation "Journal once that the run waits for input.")
  (:method ((durability null) &key prompt)
    (declare (ignore prompt))
    nil))

(defgeneric durable-step-recorded (durability name &key idempotency-key)
  (:documentation "(values T result) when NAME/IDEMPOTENCY-KEY is journaled. Does not consume it.")
  (:method ((durability null) name &key idempotency-key)
    (declare (ignore name idempotency-key))
    (values nil nil)))

(defgeneric durable-recorded-steps (durability name)
  (:documentation "Results of the journaled steps called NAME, oldest first, as
(idempotency-key . result).")
  (:method ((durability null) name)
    (declare (ignore name))
    '()))

(defgeneric durable-state-version (durability)
  (:documentation "The version of the run state the journal carries, or NIL for none.")
  (:method ((durability null)) nil))

(defun %run-durability (run)
  (and run (agent-run-durability run)))

(defun %durable-step-replayed (run name &key idempotency-key)
  (durable-step-replayed (%run-durability run) name :idempotency-key idempotency-key))

(defun %durable-record-step (run name result &key idempotency-key)
  (record-durable-step (%run-durability run) name result
                       :idempotency-key idempotency-key))

(defun %durable-wait-input (run prompt)
  (durable-wait-input (%run-durability run) :prompt prompt))

(defun %durable-peek (run name key)
  "(values T result) when NAME/KEY is journaled for RUN; does not consume."
  (durable-step-recorded (%run-durability run) name :idempotency-key key))

(defun %durable-steps (run name)
  (durable-recorded-steps (%run-durability run) name))

(defun %durable-state-version (run)
  (durable-state-version (%run-durability run)))

(defun %segment-key (run base)
  "Journal key BASE in RUN's current segment. Segment 0 (the first run) keeps
the bare key, so older journals replay; each CONTINUE-AI-AGENT-ASYNC opens a
new segment, keyed \"cN/BASE\" (#16)."
  (let ((segment (if run (agent-run-segment run) 0)))
    (if (zerop segment)
        base
        (format nil "c~d/~a" segment base))))

(defun %call-keys (run kind invocation)
  "Journal keys of INVOCATION's KIND record (\"tool\", \"hitl\") in RUN's
current segment, newest form first: KIND/STEP/ID, then KIND/ID as journals
before 0.23.3 wrote it. The step is in the key because models reuse call ids
across steps (call_0 every step, #72)."
  (let ((id (agent-invocation-id invocation)))
    (list (%segment-key run (format nil "~a/~d/~a" kind
                                    (if run (agent-run-step run) 0) id))
          (%segment-key run (format nil "~a/~a" kind id)))))

(defun %durable-call-replayed (run name keys)
  "(values T result) for the first of KEYS (see %CALL-KEYS) journaled as
step NAME."
  (dolist (key keys (values nil nil))
    (multiple-value-bind (hit result)
        (%durable-step-replayed run name :idempotency-key key)
      (when hit
        (return (values t result))))))

(defun %durable-hitl-key (run invocation)
  (first (%call-keys run "hitl" invocation)))

(defun %journal-approval (run inv &optional rules)
  "Journal an approval of INV (with the \"always\" RULES it added) under its
hitl key. Every approval path calls this: APPROVE-INVOCATION and the APPROVE /
APPROVE-ALWAYS restarts, so replay restores the decision instead of asking (or
running the handler) again. Arguments that are not the model's (edited before
the approval) are recorded too: they are what was approved (#102)."
  (let* ((arguments (agent-invocation-arguments inv))
         (proposed (%agent-invocation-model-arguments inv))
         (edited-p (and proposed (not (equalp arguments proposed)))))
    (%durable-record-step run "hitl"
                          (append (list :decision :approved)
                                  (and rules
                                       (list :rules (mapcar #'%rule-list rules)))
                                  (and edited-p (list :arguments arguments)))
                          :idempotency-key (%durable-hitl-key run inv))))

(defun %journal-denial (run inv)
  "Journal the denial already set on INV (result, error-p) under its hitl key.
Called by DENY-INVOCATION and the DENY / DENY-ALL restarts."
  (%durable-record-step run "hitl"
                        (list :decision :denied
                              :reason (agent-invocation-result inv)
                              :error-p (agent-invocation-error-p inv))
                        :idempotency-key (%durable-hitl-key run inv)))

(defun %apply-journaled-hitl (run inv)
  "If approve/deny was journaled, restore it onto INV.

The decision may have come from APPROVE-INVOCATION / DENY-INVOCATION or from a
restart (APPROVE, APPROVE-ALWAYS, DENY, DENY-ALL); either way the recorded
decision is restored and AGENT-APPROVAL-REQUIRED is not signaled again. An
approval of edited arguments restores those, checked against the rules once
more: the check INV had was on the model's arguments.

\"Always\" rules are restored onto the run (AGENT-RUN-APPROVED-PERMISSIONS) but
not re-saved to the PERMISSION-RULE-STORE: SAVE-PERMISSION-RULE ran when the
decision was made, before the decision was journaled, so a journaled always
reply implies the store already got its rules. Re-saving would write a store
the product may have edited since (a rule the user revoked would come back)."
  (when (eq (agent-invocation-status inv) :proposed)
    (multiple-value-bind (hit result)
        (%durable-call-replayed run "hitl" (%call-keys run "hitl" inv))
      (when hit
        (if (eq (getf result :decision) :approved)
            (let ((edited (getf result :arguments)))
              ;; An "always" reply: its rules decide later calls of the run.
              (%add-approved-permissions
               run (coerce-permission-rules (getf result :rules)))
              (when edited
                (setf (agent-invocation-arguments inv) edited))
              (unless (and edited (%denied-on-approval-p run inv))
                (setf (agent-invocation-status inv) :approved)))
            (setf (agent-invocation-status inv) :denied
                  (agent-invocation-result inv)
                  (or (getf result :reason) "denied")
                  (agent-invocation-error-p inv) (getf result :error-p)))
        (%emit run :invocation inv)
        t))))

(defun %apply-journaled-completion (run inv)
  "Give a :DEFERRED INV the result COMPLETE-INVOCATION journaled for it, so a
replay does not ask for the external work again (#103)."
  (when (eq (agent-invocation-status inv) :deferred)
    (multiple-value-bind (hit plist)
        (%durable-call-replayed run "tool" (%call-keys run "tool" inv))
      (when hit
        (%apply-tool-plist run inv plist)))))

(defgeneric run-ai-agent-async (agent turns &key settings tools on-event
                                on-part callback error-callback session
                                durability)
  (:documentation "Async primitive. CALLBACK gets an AGENT-RUN.
TOOLS are extra sources for this run (appended). ON-EVENT is (kind payload).
ON-PART is (lambda (llm-part)) in addition to :part on-event.
SESSION overrides AI-AGENT-SESSION for recall/remember.
DURABILITY (optional) is a journal / durable-task / agent-durability —
requires ai-agent-protocol/durability. Returns AGENT-RUN-HANDLE."))

(defgeneric run-ai-agent (agent turns &key settings tools on-event on-part
                          session durability)
  (:documentation "Await RUN-AI-AGENT-ASYNC (drives the bound event loop).")
  (:method ((agent ai-agent) turns &key settings tools on-event on-part session
            durability)
    (let ((timeout (agent-settings-timeout
                    (or (and settings (coerce-agent-settings settings))
                        (ai-agent-settings agent)))))
      (%await (lambda (ok err)
                (run-ai-agent-async agent turns
                                    :settings settings :tools tools
                                    :on-event on-event :on-part on-part
                                    :session session
                                    :durability durability
                                    :callback ok :error-callback err))
              :timeout timeout))))

(defgeneric resume-ai-agent-async (run &key callback error-callback on-event
                                  on-part durability)
  (:documentation "Continue a paused AGENT-RUN (after approve/deny/complete)."))

(defgeneric resume-ai-agent (run &key on-event on-part durability)
  (:documentation "Await RESUME-AI-AGENT-ASYNC.")
  (:method ((run agent-run) &key on-event on-part durability)
    (let ((timeout (agent-settings-timeout (agent-run-settings run))))
      (%await (lambda (ok err)
                (resume-ai-agent-async run :callback ok :error-callback err
                                       :on-event on-event :on-part on-part
                                       :durability durability))
              :timeout timeout))))

(defun approve-invocation (run invocation &key always)
  "Approve a :proposed INVOCATION once. With ALWAYS (opencode's \"always\"
reply) also allow matching calls for the rest of RUN: one :allow rule per
TOOL-PERMISSION-ALWAYS-RESOURCES goes on AGENT-RUN-APPROVED-PERMISSIONS and
through SAVE-PERMISSION-RULE into the run's PERMISSION-RULE-STORE, and every
other pending invocation those rules now allow is approved too. The rules only
answer asks: a deny rule or a policy still wins.

The permission rules and policies are checked again first, on the arguments
INVOCATION has now (a caller may have replaced them, e.g. AG-UI editedArgs):
a deny refuses it as a rule denial (TOOL-PERMISSION-DENIED result) instead of
approving it (#70).

INVOCATION is approved before the rules are saved: when SAVE-PERMISSION-RULE
signals, it stays approved (the rules still hold for RUN), and the restarts
SKIP-SAVE (per rule) and APPROVE-ONCE (drop the rules) are available."
  (when (%denied-on-approval-p run invocation)
    (setf (agent-run-pending run)
          (remove invocation (agent-run-pending run)))
    (%journal-denial run invocation)
    (%emit run :invocation invocation)
    (return-from approve-invocation run))
  (let ((rules (and always (%always-rules run invocation))))
    (setf (agent-invocation-status invocation) :approved)
    (setf (agent-run-pending run)
          (remove invocation (agent-run-pending run)))
    (unwind-protect
         (when rules
           (setf rules (%remember-approval run invocation rules)))
      (%journal-approval run invocation rules)
      (%emit run :invocation invocation))
    (when rules
      (dolist (other (%proposed-invocations run))
        (when (%now-allowed-p run other)
          (approve-invocation run other)))))
  run)

(defun deny-invocation (run invocation &key reason feedback all (by :user))
  "Reject a :proposed INVOCATION. With FEEDBACK the model gets a
TOOL-PERMISSION-DENIED error result carrying it (what to do instead);
otherwise the result is REASON (default \"denied\"). BY says who decided
(DENIAL-DECISION): :USER (default), :POLICY or :UNATTENDED; any but :USER
always gives a TOOL-PERMISSION-DENIED result. Each denial emits :PERMISSION
(:invocation :condition :decision :by) before :INVOCATION. With ALL
(opencode's \"a rejection rejects every pending request\") every other
:proposed invocation of RUN is rejected the same way."
  (%reject-invocation run invocation feedback by reason)
  (setf (agent-run-pending run)
        (remove invocation (agent-run-pending run)))
  (%journal-denial run invocation)
  (%emit run :invocation invocation)
  (when all
    (dolist (other (%proposed-invocations run))
      (deny-invocation run other :reason reason :feedback feedback :by by)))
  run)

(defun complete-invocation (run invocation result &key error-p)
  "Attach an externally executed (deferred) result and mark :done. Journaled as
the call's tool step, like the result of a tool the loop ran."
  (setf (agent-invocation-status invocation) :done
        (agent-invocation-result invocation)
        (if (stringp result) result (princ-to-string result))
        (agent-invocation-error-p invocation) error-p)
  (setf (agent-run-pending run)
        (remove invocation (agent-run-pending run)))
  (%durable-record-step run "tool"
                        (list :status :done
                              :result (agent-invocation-result invocation)
                              :error-p (and error-p t))
                        :idempotency-key (%tool-step-key run invocation))
  (%emit run :invocation invocation)
  run)

(defun %parse-defagent-body (body)
  (let ((doc nil) (slots '()) (options '()))
    (when (stringp (first body))
      (setf doc (pop body)))
    (dolist (form body)
      (cond
        ((and (consp form) (keywordp (first form)))
         (push form options))
        ((and (consp form) (symbolp (first form)))
         (push form slots))
        (t (error 'agent-error :message (format nil "bad defagent form: ~s" form)))))
    (values doc (nreverse slots) (nreverse options))))

(defmacro defagent (name superclasses &body body)
  "Define an AI-AGENT subclass. Options: (:name \"x\") (:instructions \"…\")
   (:settings form) (:tools form) (:handoffs form) (:memory form) (:session form)
   (:steering form) (:permissions form) (:permission-store form) (:model form).
   Slot forms like DEFCLASS.
   (defagent researcher ()
     \"Looks things up.\"
     (:name \"researcher\")
     (:instructions \"Be thorough.\"))"
  (multiple-value-bind (doc slots options)
      (%parse-defagent-body body)
    (let ((supers (or superclasses '(ai-agent)))
          (initargs '()))
      (unless (find 'ai-agent supers :test #'eq)
        (setf supers (append supers '(ai-agent))))
      (dolist (opt options)
        (ecase (first opt)
          (:name (setf initargs (list* :name (second opt) initargs)))
          (:instructions (setf initargs (list* :instructions (second opt) initargs)))
          (:settings (setf initargs (list* :settings (second opt) initargs)))
          (:tools (setf initargs (list* :tools (second opt) initargs)))
          (:handoffs (setf initargs (list* :handoffs (second opt) initargs)))
          (:memory (setf initargs (list* :memory (second opt) initargs)))
          (:session (setf initargs (list* :session (second opt) initargs)))
          (:steering (setf initargs (list* :steering (second opt) initargs)))
          (:permissions (setf initargs (list* :permissions (second opt) initargs)))
          (:permission-store
           (setf initargs (list* :permission-store (second opt) initargs)))
          (:model (setf initargs (list* :model (second opt) initargs)))))
      `(progn
         (defclass ,name ,supers
           ,slots
           ,@(when doc `((:documentation ,doc)))
           ,@(when initargs `((:default-initargs ,@initargs))))
         ',name))))
