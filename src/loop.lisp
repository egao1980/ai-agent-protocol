(in-package #:ai-agent-protocol)

;;; Default RUN / RESUME. Generate and sync tool handlers run %off-loop.

(defun %backend (run)
  (or (ai-agent-backend (agent-run-agent run))
      llm-protocol:*llm-backend*
      (error 'agent-error :message "no llm-backend on agent or *llm-backend*")))

(defun %run-model (run)
  "Model id passed to the backend: the run settings' :model, else the running
agent's AI-AGENT-MODEL. NIL → the backend's default model."
  (or (agent-settings-model (agent-run-settings run))
      (ai-agent-model (agent-run-agent run))))

(defun %plist-get (plist key)
  (and (consp plist) (getf plist key)))

(defun %tool-choice (run)
  "TOOL-CHOICE for this GENERATE. EXTRA :tool-choice always; :first-tool-choice
   only on step 1 (so a follow-up after a tool result is not forced)."
  (let* ((settings (agent-run-settings run))
         (extra (agent-settings-extra settings))
         (llm (agent-settings-llm settings)))
    (when (agent-run-wrap-up-p run)
      ;; Tools stay in the request (cached prefix intact); none may be called.
      (return-from %tool-choice :none))
    (or (%plist-get extra :tool-choice)
        (and (= 1 (agent-run-step run))
             (%plist-get extra :first-tool-choice))
        (and (llm-settings-p llm)
             (%plist-get (llm-settings-extra llm) :tool-choice)))))

(defun %canceled-p (run)
  (agent-run-handle-canceled-p (agent-run-handle run)))

(defun %terminal-finish-p (reason)
  (not (member reason '(:approval :deferred) :test #'eq)))

(defun %remember-run (run)
  (let ((mem (or (agent-run-memory run)
                 (ai-agent-memory (agent-run-agent run)))))
    (when mem
      (conversation:remember mem (agent-run-turns run)
                             :session (or (agent-run-session run)
                                          (%agent-session (agent-run-agent run)))
                             :replace t))))

(defun %part-plist (part)
  "Journal form of a generated PART (LLM-PROTOCOL:PART-STATE, lossless)."
  (part-state part))

(defun %plist-part (plist)
  "Read back %PART-PLIST. A part no loaded system knows (and the :unknown
records journals before 0.9 wrote for thinking and provider parts) replays as
empty text, as it always did."
  (or (part-from-state plist)
      (make-llm-text-part :text "")))

(defun %response-plist (response)
  (list :finish-reason (llm-response-finish-reason response)
        :model (llm-response-model response)
        :parts (mapcar #'%part-plist (copy-list (llm-response-parts response)))))

(defun %plist-response (plist)
  (make-llm-response
   :finish-reason (or (getf plist :finish-reason) :stop)
   :model (getf plist :model)
   :parts (mapcar #'%plist-part (getf plist :parts))))

(defun %generate-step-key (run)
  ;; /length-retry: the regenerate of a truncated tool call (0.16.0 rule 4a)
  ;; must not replay the truncated response journaled under the plain key.
  (%segment-key run (format nil "generate/~d~:[~;/wrap-up~]~:[~;/length-retry~]"
                            (agent-run-step run)
                            (agent-run-wrap-up-p run)
                            (%length-retry-step-p run))))

(defun %extra (run key &optional default)
  "KEY of the run's AGENT-SETTINGS-EXTRA plist, or DEFAULT when absent."
  (let ((extra (agent-settings-extra (agent-run-settings run))))
    (if (listp extra) (getf extra key default) default)))

(defparameter +max-steps-prompt+
  "You have reached the maximum number of steps for this task, and tools are now disabled. Reply with what you accomplished, what remains to be done, and the next step you would take."
  "User turn added for the tool-less wrap-up generate at max steps
(override per run with settings extra :max-steps-prompt).")

(defun %tool-step-key (run inv)
  ;; Step and segment in the key: local models reuse call ids (call_0) across
  ;; steps and continuations (#72). %CALL-KEYS also gives the older form.
  (first (%call-keys run "tool" inv)))

(defun %finish (run reason callback)
  (when (member reason '(:approval :deferred) :test #'eq)
    (%durable-wait-input
     run
     (list :reason reason
           :pending (mapcar (lambda (inv)
                              (list :id (agent-invocation-id inv)
                                    :name (agent-invocation-name inv)
                                    :arguments (agent-invocation-arguments inv)
                                    :status (agent-invocation-status inv)))
                            (agent-run-pending run)))))
  (setf (agent-run-finish-reason run) reason)
  (%log-run run :info "agent run finished" :reason reason)
  (when (%terminal-finish-p reason)
    (%remember-run run)
    ;; Steering posted during the last step was not delivered: say so. It
    ;; stays queued (CONTINUE delivers it) unless taken with
    ;; DRAIN-AGENT-RUN-INBOX.
    (let ((undelivered (%undelivered-inbox run)))
      (when undelivered
        (%emit run :undelivered undelivered))))
  (%emit run :finished run)
  (funcall callback run)
  run)

(defun %check-canceled (run callback)
  "T when the run finished as :canceled. CONTINUE skips the finish."
  (when (%canceled-p run)
    (let ((act (restart-case
                   (progn
                     (signal 'agent-canceled :run run :message "agent run canceled")
                     :finish)
                 (continue ()
                   :report "Ignore cancel and continue the run"
                   (progn :continue))
                 (abort ()
                   :report "Finish the run as canceled"
                   (progn :finish)))))
      (when (eq act :finish)
        (%settle-in-flight run)
        (%finish run :canceled callback)
        t))))

(defun %settle-in-flight (run)
  "A cancel ends the step: the partial assistant turn stays in history as
what the user saw, minus its tool calls (they get no results), and is no
longer in flight, so the next step opens its own turn (#29). A turn left
with no parts is dropped."
  (let ((turn (agent-run-in-flight-turn run)))
    (when turn
      (setf (agent-run-in-flight-turn run) nil
            (llm-turn-parts turn)
            (remove-if #'llm-tool-call-part-p (llm-turn-parts turn)))
      (unless (llm-turn-parts turn)
        (setf (agent-run-turns run)
              (remove turn (agent-run-turns run) :test #'eq))))))

(defun %handoff-for (run name)
  (find name (ai-agent-handoffs (agent-run-agent run))
        :key #'ai-agent-name :test #'equal))

(defun %run-tool-context (run)
  "The context the loop passes to tool sources for RUN (listing, routing,
classifying, approval): the permission context, with :RUN (#42)."
  (%permission-context run))

(defun %find-source (run name)
  (let ((sources (agent-run-sources run))
        (context (%run-tool-context run)))
    (or (find-if (lambda (s)
                   (some (lambda (d) (equal name (llm-tool-name d)))
                         (list-agent-tools s :context context)))
                 sources)
        ;; 0.17.0: a name no source lists goes to the first source that
        ;; executes it (a deferred tool called before it is listed).
        (find-if (lambda (s) (tool-executable-p s name :context context)) sources)
        (%handoff-for run name))))

(defun %emit-invocation (run inv)
  "Emit :invocation for statuses the transformer / TUI care about."
  (when (member (agent-invocation-status inv)
                '(:approved :running :done :error :denied) :test #'eq)
    (%emit run :invocation inv)))

(defun %merge-part-into-turn (turn part)
  "Append PART. Same-id tool-call parts concatenate ARGUMENTS (delta suffix).
   Copy tool-call parts so we do not mutate the backend's response objects."
  (cond
    ((llm-tool-call-part-p part)
     (let* ((id (llm-tool-call-part-id part))
            (existing (find-if (lambda (p)
                                 (and (llm-tool-call-part-p p)
                                      (equal (llm-tool-call-part-id p) id)))
                               (llm-turn-parts turn))))
       (if existing
           (setf (llm-tool-call-part-arguments existing)
                 (concatenate 'string
                              (or (llm-tool-call-part-arguments existing) "")
                              (or (llm-tool-call-part-arguments part) "")))
           (setf (llm-turn-parts turn)
                 (append (llm-turn-parts turn)
                         (list (make-llm-tool-call-part
                                :id id
                                :name (llm-tool-call-part-name part)
                                :arguments (or (llm-tool-call-part-arguments part) ""))))))))
    (t
     (setf (llm-turn-parts turn)
           (append (llm-turn-parts turn) (list part))))))

(defun %append-in-flight-part (run part)
  "First :part of a step opens an assistant turn; later parts merge into it."
  (let ((turn (agent-run-in-flight-turn run)))
    (unless turn
      (setf turn (make-llm-turn :role :assistant :parts nil)
            (agent-run-in-flight-turn run) turn
            (agent-run-turns run) (append (agent-run-turns run) (list turn))))
    (%merge-part-into-turn turn part)))

(defun %coalesce-parts (parts)
  "Merge same-id tool-call parts (argument suffixes) into one part each."
  (let ((out '())
        (tools (make-hash-table :test #'equal)))
    (dolist (p parts)
      (if (llm-tool-call-part-p p)
          (let* ((id (llm-tool-call-part-id p))
                 (ex (gethash id tools)))
            (if ex
                (setf (llm-tool-call-part-arguments ex)
                      (concatenate 'string
                                   (or (llm-tool-call-part-arguments ex) "")
                                   (or (llm-tool-call-part-arguments p) "")))
                (let ((copy (make-llm-tool-call-part
                             :id id
                             :name (llm-tool-call-part-name p)
                             :arguments (or (llm-tool-call-part-arguments p) ""))))
                  (setf (gethash id tools) copy)
                  (push copy out))))
          (push p out)))
    (nreverse out)))

(defun %commit-assistant-turn (run response)
  "RESPONSE parts are source of truth. Do not append a second assistant turn."
  (let ((existing (agent-run-in-flight-turn run))
        (parts (%coalesce-parts (copy-list (llm-response-parts response)))))
    (setf (agent-run-in-flight-turn run) nil)
    (if existing
        (setf (llm-turn-parts existing) parts)
        (setf (agent-run-turns run)
              (append (agent-run-turns run)
                      (list (make-llm-turn :role :assistant :parts parts)))))))

(defun %committed-tool-calls (run)
  "Tool-call parts from the committed assistant turn (same-id suffixes already merged)."
  (let ((turn (find :assistant (agent-run-turns run) :key #'llm-turn-role :from-end t)))
    (and turn (remove-if-not #'llm-tool-call-part-p (llm-turn-parts turn)))))

(defun %append-invocation-turn (run inv)
  (unless (agent-invocation-recorded-p inv)
    (%guard-tool-output run inv)
    (let ((turn (tool-turn (agent-invocation-id inv)
                           (or (agent-invocation-result inv) "")
                           :name (agent-invocation-name inv)
                           :error-p (agent-invocation-error-p inv))))
      (setf (agent-run-turns run) (append (agent-run-turns run) (list turn))
            (agent-invocation-recorded-p inv) t)
      (when (agent-invocation-parts inv)
        (setf (%agent-run-rich-tool-turns run)
              (append (%agent-run-rich-tool-turns run) (list (cons turn inv))))))))

(defun %prune-rich-tool-turns (run)
  "Drop %AGENT-RUN-RICH-TOOL-TURNS entries whose tool turn left AGENT-RUN-TURNS
(compaction, an edit), so their parts can be freed (#43). → the pruned alist."
  (let ((rich (%agent-run-rich-tool-turns run)))
    (when rich
      (let ((live (make-hash-table :test #'eq)))
        (dolist (turn (agent-run-turns run))
          (setf (gethash turn live) t))
        (setf (%agent-run-rich-tool-turns run)
              (remove-if-not (lambda (cell) (gethash (car cell) live)) rich))))))

(defun agent-run-rich-output-count (run)
  "How many rich tool outputs (images, files) RUN holds to send again with each
step. A compaction that drops their turns frees them."
  (length (%agent-run-rich-tool-turns run)))

(defun %rich-output-turn (invs)
  "One :user turn: per invocation of INVS, in order, a text part
\"[output of tool NAME (ID)]\" followed by its parts (the same objects)."
  (make-llm-turn
   :role :user
   :parts (loop for inv in invs
                collect (make-llm-text-part
                         :text (format nil "[output of tool ~a (~a)]"
                                       (agent-invocation-name inv)
                                       (agent-invocation-id inv)))
                append (copy-list (agent-invocation-parts inv)))))

(defun %generate-turns (run)
  "The turns GENERATE gets: AGENT-RUN-TURNS, plus one :user turn right after
each run of consecutive tool turns that holds a rich invocation's result
(AGENT-INVOCATION-PARTS). Tool results stay text; history, journals and memory
never hold the parts. A run without rich output gets AGENT-RUN-TURNS itself.
Rich entries whose tool turn is gone are pruned first (#43)."
  (let ((rich (%prune-rich-tool-turns run)))
    (if (null rich)
        (agent-run-turns run)
        (let ((out '())
              (block '()))
          (flet ((flush ()
                   (when block
                     (push (%rich-output-turn (nreverse block)) out)
                     (setf block '()))))
            (dolist (turn (agent-run-turns run))
              (unless (eq :tool (llm-turn-role turn))
                (flush))
              (push turn out)
              (let ((cell (assoc turn rich :test #'eq)))
                (when cell
                  (push (cdr cell) block))))
            (flush)
            (nreverse out))))))

(defun %record-terminal-invocations (run)
  (dolist (inv (agent-run-invocations run))
    (when (member (agent-invocation-status inv)
                  '(:done :denied :error) :test #'eq)
      (%append-invocation-turn run inv))))

(defun %switch-handoff (run specialist)
  (let ((sys (ai-agent-instructions specialist)))
    (setf (agent-run-agent run) specialist
          (agent-run-sources run) (append (ai-agent-tools specialist)
                                          (ai-agent-handoffs specialist)
                                          (copy-list (agent-run-extra run)))
          (agent-run-turns run)
          (cons (system-turn (or sys (ai-agent-name specialist)))
                (remove :system (agent-run-turns run) :key #'llm-turn-role)))
    (%emit run :handoff specialist)))

(defun %unknown-tool-text (run name)
  (let ((names (loop for d in (collect-run-tools (agent-run-agent run)
                                                 :context (%run-tool-context run)
                                                 :extra (agent-run-extra run))
                     when (llm-tool-p d) collect (llm-tool-name d))))
    (format nil "Unknown tool ~s. Call only the tools you were given~@[: ~{~a~^, ~}~]."
            name (subseq names 0 (min 40 (length names))))))

(defun %find-route (run name)
  "Where a call of NAME goes: (:source S :executable-p E), or (:unknown-text TEXT)
when no source has it. Reads the sources' tool lists, which can be a request
(MCP): call it off the loop."
  (let ((source (%find-source run name)))
    (if source
        (list :source source
              :executable-p (tool-executable-p source name
                                               :context (%run-tool-context run)))
        (list :unknown-text (%unknown-tool-text run name)))))

(defun %response-routes (run response)
  "The %FIND-ROUTE of every tool RESPONSE calls, as an alist by name. Runs on the
generate's worker, so the loop classifies the calls without waiting for a list
(#106). An error is kept as the route: it fails the run, it is no reason to
ask the model again."
  (let ((names (remove-duplicates
                (mapcar #'llm-tool-call-part-name
                        (remove-if-not #'llm-tool-call-part-p
                                       (%coalesce-parts
                                        (copy-list (llm-response-parts response)))))
                :test #'equal)))
    (mapcar (lambda (name)
              (cons name (handler-case (%find-route run name)
                           (error (e) (list :error e)))))
            names)))

(defun %route (run name routes)
  "NAME's route in ROUTES. Signals the error that finding it met."
  (let* ((entry (assoc name routes :test #'equal))
         (route (if entry (cdr entry) (%find-route run name)))
         (failure (getf route :error)))
    (when failure (error failure))
    route))

(defun %classify (run call routes)
  (let* ((name (llm-tool-call-part-name call))
         (refusal (%guard-tool-arguments run call))
         (args (or (llm-tool-call-part-arguments call) "{}"))
         (route (%route run name routes))
         (source (getf route :source))
         (inv (make-agent-invocation
               :id (llm-tool-call-part-id call) ; NIL → MAKE-AGENT-INVOCATION picks one
               :name name :arguments args :source source)))
    (setf (%agent-invocation-model-arguments inv) args)
    (cond
      ((%handoff-for run name)
       (setf (agent-invocation-status inv) :handoff
             (agent-invocation-source inv) (%handoff-for run name)))
      ((null source)
       (let ((act (restart-case
                      (progn
                        (signal 'agent-unknown-tool
                                :run run :name name
                                :message (format nil "unknown tool ~s" name))
                        :skip)
                    (use-value (result)
                      :report "Use a supplied tool result string"
                      (setf (agent-invocation-status inv) :done
                            (agent-invocation-result inv)
                            (if (stringp result) result (princ-to-string result)))
                      :used)
                    (skip-tool ()
                      :report "Record the unknown tool as an error and continue"
                      (progn :skip)))))
         (when (eq act :skip)
           (setf (agent-invocation-status inv) :error
                 (agent-invocation-error-p inv) t
                 (agent-invocation-result inv) (getf route :unknown-text)))))
      (refusal (%refuse-invocation run inv refusal))
      ((%permission-denied-p run inv source :initial))
      ((not (getf route :executable-p))
       (setf (agent-invocation-status inv) :deferred))
      ((agent-approve-p (agent-run-agent run) source name args
                        :context (%permission-context run))
       (setf (agent-invocation-status inv) :proposed))
      (t
       (setf (agent-invocation-status inv) :approved)))
    (%emit-invocation run inv)
    (%apply-journaled-hitl run inv)
    (%apply-journaled-completion run inv)
    inv))

(defun %read-approval-feedback ()
  (format *query-io* "Feedback for the model (empty for none): ")
  (force-output *query-io*)
  (let ((line (read-line *query-io*)))
    (and (plusp (length line)) (list line))))

(defun %deny-offered (run inv feedback &optional (by :user))
  (%reject-invocation run inv feedback by)
  (%journal-denial run inv)
  (%emit-invocation run inv))

(defun %approve-offered (run inv &optional rules)
  "Approve INV from an APPROVE / APPROVE-ALWAYS restart. A call the rules deny
now (a handler changed its arguments, #70) is refused instead. → T when
approved."
  (cond ((%denied-on-approval-p run inv)
         (%journal-denial run inv)
         (%emit-invocation run inv)
         nil)
        (t
         (setf (agent-invocation-status inv) :approved)
         (%journal-approval run inv rules)
         (%emit-invocation run inv)
         t)))

(defun %offer-approval (run inv)
  (when (eq (agent-invocation-status inv) :proposed)
    (restart-case
        (signal 'agent-approval-required :run run :invocation inv
                                         :message (agent-invocation-ask-reason inv))
      (approve ()
        :report "Approve the tool invocation"
        (%approve-offered run inv))
      (approve-always ()
        :report "Approve it and allow matching calls for the rest of the run"
        (unless (%denied-on-approval-p run inv)
          (let ((rules (%always-rules run inv)))
            (setf (agent-invocation-status inv) :approved)
            (unwind-protect
                 (setf rules (%remember-approval run inv rules))
              (%approve-offered run inv rules))
            (when rules
              (dolist (other (%proposed-invocations run))
                (when (%now-allowed-p run other)
                  (%approve-offered run other)))))))
      (deny (&optional feedback &key (by :user))
        :report "Deny the tool invocation"
        :interactive %read-approval-feedback
        (%deny-offered run inv feedback by))
      (deny-all (&optional feedback &key (by :user))
        :report "Deny it and every other pending invocation of the run"
        :interactive %read-approval-feedback
        (dolist (i (%proposed-invocations run))
          (%deny-offered run i feedback by)))
      (pause-for-approval ()
        :report "Pause the run for HITL approval"
        nil))))

(defun %after-invocations (run callback error-callback)
  (dolist (inv (agent-run-invocations run))
    (when (eq (agent-invocation-status inv) :proposed)
      (%offer-approval run inv)))
  ;; After the approval replies: a call a handler denied is terminal now and
  ;; needs its tool result before the next GENERATE (#27).
  (%record-terminal-invocations run)
  (let ((pending (remove-if-not
                  (lambda (i)
                    (member (agent-invocation-status i)
                            '(:proposed :deferred) :test #'eq))
                  (agent-run-invocations run)))
        (ready (remove-if-not
                (lambda (i)
                  (and (eq (agent-invocation-status i) :approved)
                       (not (agent-invocation-recorded-p i))))
                (agent-run-invocations run)))
        ;; 0.16.1 (#51): a done call whose output said :END-RUN
        (enders (remove-if-not #'agent-invocation-end-run-p
                               (agent-run-invocations run))))
    (setf (agent-run-pending run) pending)
    (cond
      ((%check-canceled run callback))
      (ready
       (%invoke-ready run ready callback error-callback))
      (pending
       (%finish run
                (if (find :deferred pending :key #'agent-invocation-status)
                    :deferred
                    :approval)
                callback))
      (enders
       ;; Every call of the step is recorded: no model step follows. The
       ;; flag is spent, so a CONTINUE of this run generates again.
       (dolist (i enders) (setf (agent-invocation-end-run-p i) nil))
       (%finish run :tool-end callback))
      (t
       (%tick-run run callback error-callback)))))

(defun %invoke-ready (run invs callback error-callback)
  (if (null invs)
      (%after-invocations run callback error-callback)
      (let ((lock (bt:make-lock "ai-agent-join"))
            (left (length invs))
            (failed nil)
            (next (%on-run run (lambda ()
                                 (%after-invocations run callback error-callback)))))
        (flet ((one-done ()
                 (bt:with-lock-held (lock)
                   (decf left)
                   (when (and (zerop left) (not failed))
                     (%call-on-loop next))))
               ;; #41: a tool failure that fails the run; the first one wins.
               (fail (c)
                 (when (bt:with-lock-held (lock)
                         (prog1 (not failed) (setf failed t)))
                   (funcall error-callback c))))
          (dolist (inv invs)
            (setf (agent-invocation-status inv) :running)
            (%emit-invocation run inv)
            (%invoke-one-tool run inv #'one-done #'fail))))))

(defun %apply-tool-plist (run inv plist)
  (setf (agent-invocation-status inv) (or (getf plist :status) :done)
        (agent-invocation-result inv) (getf plist :result)
        (agent-invocation-error-p inv) (getf plist :error-p)
        ;; 0.16.1 (#51): live and replayed alike
        (agent-invocation-end-run-p inv) (and (getf plist :end-run) t))
  (%emit-invocation run inv))

(defun %record-tool-failure (run inv condition)
  "Record INV as failed with CONDITION, the error its handler signalled. A
refusal (TOOL-FAILURE-KIND :DENIED, e.g. a source's own TOOL-PERMISSION-DENIED)
is recorded like a rule denial: status :DENIED and a :PERMISSION event."
  (if (eq (tool-failure-kind condition) :denied)
      (%refuse-invocation run inv condition)
      (setf (agent-invocation-status inv) :error
            (agent-invocation-error-p inv) t
            (agent-invocation-result inv)
            (tool-failure-text condition (agent-invocation-name inv)))))

(defun %tool-output-values (result)
  "→ (values TEXT PARTS STRUCTURED END-RUN) of a tool CALLBACK value: a string,
an AGENT-TOOL-OUTPUT, or anything else (printed)."
  (typecase result
    (string (values result nil nil nil))
    (agent-tool-output (values (or (agent-tool-output-text result) "")
                               (agent-tool-output-parts result)
                               (agent-tool-output-structured result)
                               (agent-tool-output-end-run-p result)))
    (t (values (princ-to-string result) nil nil nil))))

(defun %tool-succeeded (run inv key result done)
  "Record RESULT, the callback value of INV's tool, then call DONE."
  (multiple-value-bind (text parts structured end-run) (%tool-output-values result)
    ;; Journals record TEXT only, plus the end-run flag (0.16.1).
    (let ((plist (list* :status :done
                        :result text
                        :error-p nil
                        (and end-run (list :end-run t)))))
      (%durable-record-step run "tool" plist :idempotency-key key)
      (setf (agent-invocation-parts inv) parts
            (agent-invocation-structured inv) structured)
      (%apply-tool-plist run inv plist)
      (funcall done))))

(defun %nested-agent-canceled-p (inv)
  "T when INV ran an agent that was canceled, as its run was."
  (let ((handle (%agent-invocation-nested-handle inv)))
    (and handle (agent-run-handle-canceled-p handle))))

(defun %tool-failed (run inv key c done fail)
  "INV's tool failed with C: offer the AGENT-TOOL-ERROR restarts, record the
outcome, then call DONE, or FAIL with C when it fails the run."
  (let ((act (restart-case
                 (progn
                   (signal 'agent-tool-error
                           :run run
                           :invocation inv
                           :cause c
                           :name (agent-invocation-name inv)
                           :message (princ-to-string c))
                   ;; #41: unhandled, a :FATAL cause fails the run; others are
                   ;; recorded and the run goes on.
                   (if (eq (tool-failure-kind c) :fatal) :fail :skip))
               (use-value (result)
                 :report "Use a supplied tool result string"
                 (setf (agent-invocation-status inv) :done
                       (agent-invocation-error-p inv) nil
                       (agent-invocation-result inv)
                       (if (stringp result) result (princ-to-string result)))
                 :used)
               (skip-tool ()
                 :report "Record the tool error and continue"
                 (progn :skip))
               (abort ()
                 :report "Fail the run with the tool error"
                 (progn :fail)))))
    (unless (eq act :used)
      (%log-run run :warn "tool failed"
                    :tool (agent-invocation-name inv) :call (agent-invocation-id inv)
                    :kind (tool-failure-kind c) :error (type-of c))
      (%record-tool-failure run inv c))
    ;; A failure of the run is shown to observers, not journaled: a resumed run
    ;; calls the tool again.
    (unless (or (eq act :fail) (%nested-agent-canceled-p inv))
      (%durable-record-step run "tool"
                            (list :status (agent-invocation-status inv)
                                  :result (agent-invocation-result inv)
                                  :error-p (agent-invocation-error-p inv))
                            :idempotency-key key))
    (%emit-invocation run inv)
    (if (eq act :fail)
        (funcall fail c)
        (funcall done))))

(defun %cancel-nested-agents (run)
  "Cancel the agents RUN is running as tools."
  (dolist (inv (agent-run-invocations run))
    (let ((handle (%agent-invocation-nested-handle inv)))
      (when (and handle (eq :running (agent-invocation-status inv)))
        (cancel-agent-run handle)))))

(defun %invoke-one-tool (run inv done fail)
  (let ((key (%tool-step-key run inv)))
    (multiple-value-bind (hit plist)
        (%durable-call-replayed run "tool" (%call-keys run "tool" inv))
      (cond
        (hit
         (when (agent-run-journal-state run)
           (%replay-tool-state run inv plist))
         (%apply-tool-plist run inv plist)
         (funcall done))
        (t
         ;; :ALWAYS — a call that ends after the run failed is still journaled.
         (let ((token (invoke-tool-async
                       (agent-invocation-source inv)
                       (agent-invocation-name inv)
                       (agent-invocation-arguments inv)
                       :context (list :run run :invocation inv)
                       :callback (%on-run run
                                          (lambda (result)
                                            (%tool-succeeded run inv key result done))
                                          :always t)
                       :error-callback (%on-run run
                                                (lambda (c)
                                                  (%tool-failed run inv key c done fail))
                                                :always t))))
           (when (agent-run-handle-p token)
             (setf (%agent-invocation-nested-handle inv) token)
             ;; A cancel that landed before the handle was here did not see it.
             (when (%canceled-p run)
               (cancel-agent-run token)))))))))

(defun %supersede-step-calls (run invs handoff)
  "Settle every call of INVS still open (approved, asked, deferred, a second
handoff) when HANDOFF takes the run: an error result saying the handoff
superseded it, so each tool call has its result before the next GENERATE and
nothing of the old agent's step runs later (#71)."
  (let ((to (ai-agent-name (agent-invocation-source handoff))))
    (dolist (inv invs)
      (when (and (not (eq inv handoff))
                 (member (agent-invocation-status inv)
                         '(:approved :proposed :deferred :handoff) :test #'eq))
        (setf (agent-invocation-status inv) :error
              (agent-invocation-error-p inv) t
              (agent-invocation-result inv)
              (format nil "Not run: the handoff to ~a in the same step took over the run. ~
                           Call it again if it is still needed." to))
        (%emit-invocation run inv)))))

(defun %on-generate (run response routes callback error-callback)
  (when (%check-canceled run callback)
    (return-from %on-generate))
  ;; 0.16.0 rule 4a: a cut-off tool call → drop RESPONSE before commit
  ;; and regenerate the step with more output tokens.
  (when (%length-retry-p run response)
    (return-from %on-generate
      (%retry-truncated run callback error-callback)))
  (setf (agent-run-last-response run) response)
  (%commit-assistant-turn run response)
  (setf (agent-run-usage-anchor run) (length (agent-run-turns run))
        (agent-run-generate-attempt run) 1)
  (%track-continuation run response)
  (%emit run :response response)
  (when (agent-run-wrap-up-p run)
    (%strip-tool-calls run)
    (return-from %on-generate (%finish run :max-steps callback)))
  (let ((calls (%committed-tool-calls run))
        (reason (llm-response-finish-reason response)))
    (cond
      ((and (null calls) (%continue-output-p run reason))
       (%continue-output run response callback error-callback))
      ((null calls)
       (%finish-or-await-subagents run (or reason :stop)
                                   callback error-callback))
      (t
       (let* ((cut (and (eq reason :length) (car (last calls))))
              (invs (append (mapcar (lambda (c) (%classify run c routes))
                                    (if cut (butlast calls) calls))
                            (and cut (list (%truncated-invocation run cut routes))))))
         (setf (agent-run-invocations run)
               (append (agent-run-invocations run) invs))
         (let ((handoff (find :handoff invs :key #'agent-invocation-status)))
           (if handoff
               (progn
                 (%switch-handoff run (agent-invocation-source handoff))
                 (setf (agent-invocation-status handoff) :done
                       (agent-invocation-result handoff)
                       (format nil "handed off to ~a"
                               (ai-agent-name (agent-invocation-source handoff))))
                 (%emit-invocation run handoff)
                 ;; #71: the other calls of the step get their result now; none runs
                 ;; under the new agent.
                 (%supersede-step-calls run invs handoff)
                 (dolist (inv invs)
                   (%append-invocation-turn run inv))
                 (%tick-run run callback error-callback))
               (let ((ready (remove-if-not
                             (lambda (i)
                               (eq (agent-invocation-status i) :approved))
                             invs)))
                 (%invoke-ready run ready callback error-callback)))))))))

(defun %park-generate-wait (run callback eb el)
  "0.19.0 (cl-stack-code#59): an in-flight generate is a wait, parked in
AGENT-RUN-WAITER as a retry backoff is. CANCEL-AGENT-RUN calls the waiter from
any thread; it hops to the loop and finishes the run :CANCELED there
(%CHECK-CANCELED: CONTINUE keeps waiting) instead of waiting for the request
to end. → a function of an optional SETTLE flag, called on the loop when a
part (SETTLE NIL) or the generate's result (SETTLE T) arrives: T means the step
is still live, NIL means the run already finished and the arrival is dropped."
  (let ((done nil) (waiter nil))
    (labels ((park ()
               (setf (agent-run-waiter run) waiter))
             (unpark ()
               (when (eq (agent-run-waiter run) waiter)
                 (setf (agent-run-waiter run) nil)))
             (wake-on-loop ()
               (unless done
                 (if (%canceled-p run)
                     (progn
                       (setf done t)
                       (unpark)
                       (unless (%check-canceled run callback)
                         ;; CONTINUE: keep waiting for the generate.
                         (setf done nil)
                         (park)))
                     ;; Some other wake (a post to the inbox): keep waiting.
                     (park)))))
      (setf waiter (let ((wake (%in-context (%on-run run #'wake-on-loop))))
                     (lambda () (event:wake-call eb el wake))))
      (park)
      ;; A cancel that landed before the waiter was parked found no waiter.
      (when (%canceled-p run)
        (funcall waiter))
      (lambda (&optional settle)
        (cond (done nil)
              (settle (setf done t) (unpark) t)
              (t t))))))

(defun %request-response (run turns choice llm-settings emit-part)
  "Ask the backend for this step's response: streamed, or all at once when it
cannot stream. EMIT-PART gets each part. Runs on a worker."
  (let ((backend (%backend run))
        (keys (list :model (%run-model run)
                    :settings llm-settings
                    :tools (collect-run-tools (agent-run-agent run)
                                              :context (%run-tool-context run)
                                              :extra (agent-run-extra run))
                    :tool-choice choice)))
    (handler-case
        (apply #'stream-generate backend turns :on-part emit-part keys)
      (llm-unsupported ()
        (let ((response (apply #'generate backend turns keys)))
          (mapc emit-part (llm-response-parts response))
          response)))))

(defun %generate-failed (run key c callback error-callback)
  "This step's generate failed with C: offer the AGENT-GENERATE-ERROR restarts,
then recover or fail the run."
  (let* ((compact-instructions nil)
         (supplied nil)
         (act (restart-case
                  (progn
                    (signal 'agent-generate-error
                            :run run
                            :step (agent-run-step run)
                            :cause c
                            :message (princ-to-string c))
                    :fail)
                (retry ()
                  :report "Retry GENERATE"
                  (progn :retry))
                (compact-and-retry (&optional instructions)
                  ;; 0.18.0 (#47): offered when the run has a compactor.
                  :report "Compact the run's turns, then retry GENERATE"
                  :test (lambda (condition)
                          (declare (ignore condition))
                          (%compactor run))
                  :interactive (lambda ()
                                 (format *query-io* "Summary instructions (empty for none): ")
                                 (force-output *query-io*)
                                 (let ((line (read-line *query-io* nil "")))
                                   (and (plusp (length line)) (list line))))
                  (check-type instructions (or null string))
                  (setf compact-instructions instructions)
                  :compact)
                (use-value (response)
                  :report "Use a supplied LLM-RESPONSE"
                  (setf supplied response)
                  :used)
                (abort ()
                  :report "Fail the generate step"
                  (progn :fail)))))
    (ecase act
      (:retry
       (%discard-in-flight run)
       (%do-generate run callback error-callback))
      (:compact
       (%compact-and-retry run c compact-instructions callback error-callback))
      (:used
       (%await-response run key
                        (lambda (emit-part)
                          (declare (ignore emit-part))
                          supplied)
                        callback error-callback))
      (:fail
       (%recover-generate run c callback error-callback)))))

(defun %await-response (run key produce callback error-callback &key journaled)
  "Call PRODUCE on a worker for this step's response and go on with it on the
loop, while the run waits (%PARK-GENERATE-WAIT). PRODUCE gets a function to pass
each streamed part to. The worker also finds the sources of the tools the
response calls. The response is journaled under KEY unless JOURNALED. With
guardrails its parts are only shown once the whole response is checked."
  (multiple-value-bind (eb el) (%event-context)
    (let* ((live (%park-generate-wait run callback eb el))
           (guarded (%extra run :guardrails))
           (part-arrived (%on-run run
                                  (lambda (part)
                                    ;; Parts of a canceled step are dropped.
                                    (when (funcall live)
                                      (%append-in-flight-part run part)
                                      (%emit run :part part))))))
      (%off-loop
       (lambda ()
         (let ((response (funcall produce
                                  (lambda (part)
                                    ;; Capture EB/EL — worker has no *event-loop* binding.
                                    (unless guarded
                                      (event:wake-call
                                       eb el
                                       (%in-context
                                        (lambda () (funcall part-arrived part)))))))))
           (cons response (%response-routes run response))))
       (%on-run run
                (lambda (result)
                  (destructuring-bind (response . routes) result
                    ;; A late response of a canceled step is dropped.
                    (when (funcall live t)
                      (unless journaled
                        (%durable-record-step run "generate" (%response-plist response)
                                              :idempotency-key key))
                      (let ((response (%guard-response run response)))
                        (when (and guarded (not journaled))
                          (dolist (part (llm-response-parts response))
                            (%emit run :part part)))
                        (%on-generate run response routes callback error-callback))))))
       (%on-run run
                (lambda (c)
                  (when (and (funcall live t)
                             ;; A canceled run whose request failed (the cancel
                             ;; may be why) finishes :canceled, not as a failure.
                             (not (%check-canceled run callback)))
                    (%generate-failed run key c callback error-callback))))))))

(defun %do-generate (run callback error-callback)
  (let ((key (%generate-step-key run)))
    (multiple-value-bind (hit plist)
        (%durable-step-replayed run "generate" :idempotency-key key)
      (if hit
          (%await-response run key
                           (lambda (emit-part)
                             (declare (ignore emit-part))
                             (%plist-response plist))
                           callback error-callback :journaled t)
          (let ((choice (%tool-choice run))
                ;; On the loop, before the worker starts: rich tool output's :user turns.
                (turns (%generate-turns run))
                ;; 0.16.0 rule 4a: a copy with raised max tokens on a length retry.
                (llm-settings (%step-llm-settings run)))
            (%await-response run key
                             (lambda (emit-part)
                               (%request-response run turns choice llm-settings emit-part))
                             callback error-callback))))))

(defun %discard-in-flight (run)
  "Drop the partial assistant turn a failed streaming step left behind."
  (let ((turn (agent-run-in-flight-turn run)))
    (when turn
      (setf (agent-run-turns run) (remove turn (agent-run-turns run) :test #'eq)
            (agent-run-in-flight-turn run) nil))))

(defun %strip-tool-calls (run)
  "The wrap-up reply may not call tools: drop any calls it made anyway, so
history never holds a call without a result."
  (let ((turn (find :assistant (agent-run-turns run) :key #'llm-turn-role
                                                     :from-end t)))
    (when turn
      (setf (llm-turn-parts turn)
            (or (remove-if #'llm-tool-call-part-p (llm-turn-parts turn))
                (list (make-llm-text-part :text "(max steps reached)")))))))

(defun %compact-and-retry (run c instructions callback error-callback)
  "The COMPACT-AND-RETRY restart (#47): compact the run's turns now, with
INSTRUCTIONS for the summary, then GENERATE again. Nothing to compact fails
the step with C. The step counts as compacted, so the overflow recovery does
not compact it a second time."
  (setf (agent-run-compacted-step run) (agent-run-step run))
  (%discard-in-flight run)
  (%maybe-compact run
                  (lambda (did)
                    (if did
                        (%generate-with-instructions run callback error-callback)
                        (funcall error-callback c)))
                  error-callback
                  :force t
                  :reason (if (typep c 'llm-context-overflow) :overflow :manual)
                  :instructions instructions))

(defun %give-up-generate (run c error-callback)
  (apply #'%log-run run :warn "model call failed, giving up" (%error-fields c))
  (funcall error-callback c))

(defun %recover-generate (run c callback error-callback)
  "No handler recovered generate failure C. Compact once on context overflow;
retry what the retry policy covers after its delay (on the loop, without
blocking it); otherwise fail the run."
  (let ((step (agent-run-step run))
        (attempt (agent-run-generate-attempt run)))
    (cond
      ((and (typep c 'llm-context-overflow)
            (%compactor run)
            (not (eql (agent-run-compacted-step run) step)))
       (setf (agent-run-compacted-step run) step)
       (%discard-in-flight run)
       (%log-run run :warn "prompt too long, compacting" :attempt attempt)
       (%emit run :retry (%retry-payload :context-overflow c attempt 0))
       (%maybe-compact run
                       (lambda (did)
                         (if did
                             (%generate-with-instructions run callback error-callback)
                             (%give-up-generate run c error-callback)))
                       error-callback
                       :force t :reason :overflow))
      (t
       (let* ((policy (%extra run :retry-policy *retry-policy*))
              (class (llm-retry-class c))
              (delay (retry-delay policy c attempt)))
         (cond
           ((null delay)
            (%give-up-generate run c error-callback))
           (t
            (setf (agent-run-generate-attempt run) (1+ attempt))
            (%discard-in-flight run)
            (apply #'%log-run run :warn "model call failed, retrying"
                                  :class class :attempt attempt :delay delay (%error-fields c))
            ;; 0.16.0 rule 1: park the wait first, so a cancel — even one
            ;; made from inside the :retry emit — ends it at once.
            (%backoff run delay
                      (lambda () (%do-generate run callback error-callback))
                      callback)
            (%emit run :retry (%retry-payload class c attempt delay policy)))))))))

;;; --- agent-side compaction -------------------------------------------------
;;; Settings extra :compaction is a conversation memory (e.g. summary-memory);
;;; COMPACT-TURNS on it shrinks the run's turns. It runs before a step whose
;;; prompt (measured usage + estimate) exceeds :compact-at, or the model's
;;; context window less the completion reserve, and once on context overflow.
;;; API-side compaction is the backend's job (llm-protocol-anthropic
;;; :server-compaction); the two can be combined.

(defun %compactor (run)
  (%extra run :compaction))

(defun %compact-limit (run backend)
  (or (%extra run :compact-at)
      (let ((window (context-window backend (%run-model run)))
            (llm (coerce-settings (agent-settings-llm (agent-run-settings run)))))
        (and window
             (- window (or (and llm (llm-settings-max-tokens llm)) 4096))))))

(defun %compact-step-key (run force)
  (%segment-key run (format nil "compact/~d~:[~;/overflow~]"
                            (agent-run-step run) force)))

(defun %compaction-record (old new)
  "Journal form of a compaction OLD → NEW: the turns NEW kept from the end of
OLD (:keep, by identity) and the new turns before them (:head, e.g. the
summary)."
  (let ((keep (loop for a in (reverse old)
                    for b in (reverse new)
                    while (eq a b)
                    count t)))
    (list :did t
          :keep keep
          :head (mapcar #'%turn-state (butlast new keep)))))

(defun %compaction-turns (old record)
  "OLD's turns after replaying compaction RECORD."
  (append (mapcar #'%state-turn (getf record :head))
          (last old (getf record :keep))))

(defun %maybe-compact (run next error-callback
                       &key force (reason (if force :overflow :threshold))
                         instructions key)
  "Call NEXT with T after compacting the run's turns, or NIL when nothing was
compacted. Counting and summarizing run off the loop. Under :durability the
outcome is journaled and replayed verbatim: no second summarizer call, and the
replayed history is the one the run had (#17). REASON goes to the :COMPACTED
event (:threshold, :overflow or :manual); INSTRUCTIONS are added to the
summary prompt for this call only; KEY overrides the journal key (0.16.0)."
  (let ((mem (%compactor run)))
    (if (null mem)
        (funcall next nil)
        (let* ((turns (agent-run-turns run))
               (backend (%backend run))
               (anchor (agent-run-usage-anchor run))
               (response (agent-run-last-response run))
               (usage (and anchor response (llm-response-usage response)))
               (key (or key (%compact-step-key run force)))
               ;; COMPACT-AGENT-RUN compacts an idle run: no live drive
               (drive (%agent-run-drive run))
               (driven (and drive (run-drive-live-p drive))))
          (flet ((apply-compacted (new keep tokens)
                   (setf (agent-run-turns run) new
                         (agent-run-usage-anchor run) nil)
                   (%instructions-compacted run)
                   (%prune-rich-tool-turns run)
                   ;; 0.18.0 (#48): :TURNS-BEFORE is the history compacted, :REPLACED the
                   ;; turns the summary stands for (all but the KEEP kept from the end).
                   (%emit run :compacted (list :before (length turns)
                                               :after (length new)
                                               :reason reason
                                               :summary (butlast new keep)
                                               :keep keep
                                               :tokens-before tokens
                                               :turns-before turns
                                               :replaced (butlast turns keep)))))
            (multiple-value-bind (hit record)
                (%durable-step-replayed run "compact" :idempotency-key key)
              (when hit
                (let ((did (getf record :did)))
                  (when did
                    ;; Records before 0.16.0 have no :tokens-before → NIL.
                    (apply-compacted (%compaction-turns turns record)
                                     (getf record :keep)
                                     (getf record :tokens-before)))
                  (return-from %maybe-compact (funcall next did)))))
            (%off-loop
             (lambda ()
               (let* ((limit (and (not force) (%compact-limit run backend)))
                      (tokens (and limit
                                   (anchored-token-count backend turns
                                                         :usage usage
                                                         :anchor-count (or anchor 0)))))
                 (when (or force (and tokens (> tokens limit)))
                   (cons tokens
                         (multiple-value-list
                          (%compact-turns-with mem turns backend instructions))))))
             (%guarded
              error-callback
              (lambda (result)
                (unless (and driven (not (run-drive-live-p drive))) ; the run ended meanwhile
                  (destructuring-bind (&optional tokens new did) result
                    (let* ((did (and did
                                     ;; A manual compaction raced by a continue:
                                     ;; the result no longer matches the turns.
                                     (or (not (eq reason :manual))
                                         (eq turns (agent-run-turns run)))
                                     t))
                           (record (if did
                                       (list* :reason reason :tokens-before tokens
                                              (%compaction-record turns new))
                                       (list :did nil))))
                      (%durable-record-step run "compact" record :idempotency-key key)
                      (when did
                        (apply-compacted new (getf record :keep) tokens))
                      (funcall next did))))))
             error-callback))))))

(defun %wrap-up-or-finish (run callback error-callback)
  "At max steps: one more GENERATE with tools disabled so the run ends with a
summary instead of a dangling tool loop (settings extra :max-steps-wrap-up nil
turns it off), then finish :max-steps."
  (if (or (agent-run-wrap-up-p run)
          (not (%extra run :max-steps-wrap-up t)))
      (%finish run :max-steps callback)
      (progn
        ;; Wrap-up first: drain and injection journal under the wrap-up key.
        (setf (agent-run-wrap-up-p run) t)
        (%drain-inbox run)
        (%guard-input run)
        (unless (%inject-instructions-or-fail run error-callback)
          (return-from %wrap-up-or-finish))
        (setf (agent-run-turns run)
              (append (agent-run-turns run)
                      (list (user-turn (%extra run :max-steps-prompt
                                               +max-steps-prompt+)))))
        (%emit run :wrap-up (agent-run-step run))
        (%do-generate run callback error-callback))))

(defun %tick-run (run callback error-callback)
  (when (%check-canceled run callback)
    (return-from %tick-run))
  (let ((max (or (%agent-run-step-limit run)
                 (agent-settings-max-steps (agent-run-settings run))
                 20)))
    (when (>= (agent-run-step run) max)
      (let ((act (restart-case
                     (progn
                       (signal 'agent-max-steps
                               :run run
                               :message (format nil "max steps ~a" max))
                       :finish)
                   (continue ()
                     :report "Allow one more step and continue"
                     ;; On the run: the settings object is the agent's own (#97).
                     (setf (%agent-run-step-limit run) (1+ max))
                     (progn :continue))
                   (abort ()
                     :report "Stop the run"
                     (progn :finish)))))
        (when (eq act :finish)
          (return-from %tick-run
            (%wrap-up-or-finish run callback error-callback)))))
    (incf (agent-run-step run))
    (%emit run :step (agent-run-step run))
    (%drain-inbox run)
    (%guard-input run)
    (%maybe-compact run
                    (lambda (did)
                      (declare (ignore did))
                      (%generate-with-instructions run callback error-callback))
                    error-callback)))

(defun %inject-instructions-or-fail (run error-callback)
  "Inject discovered instructions. T to go on; a steer error fails the run
through ERROR-CALLBACK → NIL. (STEER-INSTRUCTION-UNREADABLE offers CONTINUE /
USE-VALUE to a handler bound around the loop.)"
  (handler-case (progn (%inject-instructions run) t)
    (steer:steer-error (e)
      (funcall error-callback e)
      nil)))

(defun %generate-with-instructions (run callback error-callback)
  (when (%inject-instructions-or-fail run error-callback)
    (%do-generate run callback error-callback)))

(defmethod run-ai-agent-async ((agent ai-agent) turns &key settings tools on-event
                               on-part callback error-callback session durability)
  (%event-context)
  (let* ((settings (or (and settings (coerce-agent-settings settings))
                       (coerce-agent-settings (ai-agent-settings agent))))
         (handle (make-instance 'agent-run-handle))
         (extra (copy-list tools))
         (sid (%agent-session agent nil session))
         (dur (coerce-agent-durability durability))
         (run (make-agent-run
               :agent agent
               :turns (prepare-agent-turns agent turns
                                           :context (list :session sid))
               :handle handle
               :on-event on-event
               :on-part on-part
               :extra extra
               :sources (append (ai-agent-tools agent)
                                (ai-agent-handoffs agent)
                                extra)
               :settings settings
               :session sid
               :memory (ai-agent-memory agent)
               :durability dur)))
    (setf (agent-run-parent run) *subagent-parent*)
    (setf (%agent-run-inherited-permission-policies run) *inherited-permission-policies*)
    (%init-run-instructions run)
    (%init-journal-state run)
    (multiple-value-bind (ok err)
        (%begin-drive run callback error-callback)
      (%call-driving (%agent-run-drive run) (lambda ()
                                              (%log-run run :info "agent run started" :agent (ai-agent-name agent))
                                              (%emit run :started run)))
      (%call-on-loop (%on-run run (lambda () (%tick-run run ok err)))))
    handle))

(defmethod resume-ai-agent-async ((run agent-run) &key callback error-callback
                                  on-event on-part durability)
  (%event-context)
  (when on-event
    (setf (agent-run-on-event run) on-event))
  (when on-part
    (setf (agent-run-on-part run) on-part))
  (when durability
    (setf (agent-run-durability run) (coerce-agent-durability durability))
    (%init-journal-state run))
  (%log-run run :info "agent run resumed")
  (setf (agent-run-finish-reason run) nil)
  (let ((ready (remove-if-not (lambda (i)
                                (eq (agent-invocation-status i) :approved))
                              (agent-run-invocations run))))
    (multiple-value-bind (ok err) (%begin-drive run callback error-callback)
      (%call-on-loop (%on-run run (lambda () (%invoke-ready run ready ok err)))))
    (agent-run-handle run)))
