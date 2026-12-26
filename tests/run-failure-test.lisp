(in-package #:ai-agent-protocol/tests)

;;; 2026-12-25 review: how a run ends when something in it fails (#91, #97-#100).

;;; --- #91: an error from :on-event fails the run, whatever the emit site ---

(defun %boom-agent (scenario)
  "→ (values AGENT TURNS) of a run that emits the events of SCENARIO."
  (flet ((agent (backend &rest args &key extra (max-steps 20) &allow-other-keys)
           (apply #'make-ai-agent
                  :name "x" :backend backend
                  :settings (make-agent-settings :timeout 10 :max-steps max-steps :extra extra)
                  :allow-other-keys t args))
         (scripted (&rest responses)
           (make-mock-llm-backend :handler (apply #'%scripted responses)))
         (tool ()
           (make-function-tool :name "t" :handler (lambda (args) (declare (ignore args)) "ok"))))
    (ecase scenario
      (:plain (values (agent (scripted (%resp "hi"))) "hi"))
      (:tool (values (agent (scripted (%call "c1" "t" "{}") (%resp "done"))
                            :tools (list (tool)))
                     "hi"))
      (:overflow
       (values (agent (make-mock-llm-backend
                       :handler (lambda (b turns &key &allow-other-keys)
                                  (declare (ignore b))
                                  (if (find-if #'conversation-protocol:summary-turn-p turns)
                                      (%resp "fits now")
                                      (error 'llm-context-overflow :status 400 :message "too long"))))
                      :extra (list :compaction (conversation-protocol:make-summary-memory
                                                :backend (%summarizer) :tail-tokens 1)))
               (%history)))
      (:transient
       (values (agent (scripted (lambda () (error 'llm-overloaded :status 529)) (%resp "late"))
                      :extra (list :retry-policy (make-retry-policy :base-delay 1 :max-delay 1)))
               "hi"))
      (:max-steps
       (values (agent (scripted (%call "c1" "t" "{}") (%resp "summary"))
                      :max-steps 1 :tools (list (tool)))
               "hi"))
      (:handoff
       (values (agent (scripted (%call "c1" "other" "{}"))
                      :handoffs (list (make-ai-agent :name "other" :backend (scripted (%resp "mine")))))
               "hi"))
      (:subagent
       (values (agent (%parent-backend #'%one-spawn-plan)
                      :tools (list (make-subagent-tool
                                    (list (make-ai-agent :name "helper" :backend (%slow-echo 0.1))))))
               "go")))))

(defun %run-with-boom (scenario boom-p &key (via :on-event))
  "Run SCENARIO with an observer that signals \"boom\" when BOOM-P holds for an
event. → (values RESULT-OR-CONDITION SECONDS SIGNALLED-P)."
  (let* ((start (get-internal-real-time))
         (signalled nil)
         (observer (lambda (kind payload)
                     (when (funcall boom-p kind payload)
                       (setf signalled t)
                       (error "boom"))))
         (result (with-agent-loop
                   (multiple-value-bind (agent turns) (%boom-agent scenario)
                     (handler-case
                         (if (eq via :on-part)
                             (run-ai-agent agent turns
                                           :on-part (lambda (part) (funcall observer :part part)))
                             (run-ai-agent agent turns :on-event observer))
                       (error (c) c))))))
    (values result
            (/ (- (get-internal-real-time) start) internal-time-units-per-second)
            signalled)))

(defun %status-is (status)
  (lambda (kind payload)
    (and (eq kind :invocation) (eq status (agent-invocation-status payload)))))

(defun %kind-is (wanted)
  (lambda (kind payload)
    (declare (ignore payload))
    (eq kind wanted)))

(defun %subagent-event-is (event)
  (lambda (kind payload)
    (and (eq kind :subagent) (eq event (getf payload :event)))))

(deftest-parametrize on-event-error-fails-the-run-at-once
    ((scenario boom-p)
     (:plain (%kind-is :started))
     (:plain (%kind-is :step))
     (:plain (%kind-is :part))
     (:plain (%kind-is :response))
     (:plain (%kind-is :finished))
     (:tool (%status-is :approved))
     (:tool (%status-is :running))
     (:tool (%status-is :done))
     (:overflow (%kind-is :retry))
     (:overflow (%kind-is :compacted))
     (:transient (%kind-is :retry))
     (:max-steps (%kind-is :wrap-up))
     (:handoff (%kind-is :handoff))
     (:subagent (%subagent-event-is :started))
     (:subagent (%subagent-event-is :reported))
     (:subagent (%kind-is :waiting)))
  (multiple-value-bind (result seconds signalled) (%run-with-boom scenario boom-p)
    (ok signalled "the scenario emits the event")
    (ok (and (typep result 'error) (string= "boom" (princ-to-string result)))
        "the run fails with the observer's own condition")
    (ok (< seconds 5) "without waiting for the timeout")))

(deftest on-part-error-fails-the-run-at-once
  (multiple-value-bind (result seconds signalled)
      (%run-with-boom :plain (%kind-is :part) :via :on-part)
    (ok signalled)
    (ok (string= "boom" (princ-to-string result)))
    (ok (< seconds 5))))

(deftest a-failed-run-does-not-go-on
  (testing "the retry parked before the :retry event is dropped with the run"
    (with-agent-loop
      (let* ((calls 0)
             (failures '())
             (finished nil)
             (agent (make-ai-agent
                     :name "x"
                     :backend (make-mock-llm-backend
                               :handler (lambda (b turns &key &allow-other-keys)
                                          (declare (ignore b turns))
                                          (if (= 1 (incf calls))
                                              (error 'llm-overloaded :status 529)
                                              (%resp "late"))))
                     :settings (make-agent-settings
                                :timeout 10
                                :extra (list :retry-policy (make-retry-policy :base-delay 0.1
                                                                              :max-delay 0.1))))))
        (run-ai-agent-async agent "hi"
                            :on-event (lambda (kind payload)
                                        (declare (ignore payload))
                                        (when (eq kind :retry) (error "boom")))
                            :callback (lambda (run) (setf finished run))
                            :error-callback (lambda (c) (push c failures)))
        ;; A second run keeps the loop going well past the retry delay.
        (run-ai-agent (make-ai-agent :name "y" :backend (%slow-echo 0.6)) "wait")
        (ok (= 1 (length failures)))
        (ok (null finished))
        (ok (= 1 calls) "no generate after the failure")))))

;;; --- #98: a failed resume or continue takes the background subagents along ---

(defun %status-after-a-late-failure (second-reply reenter)
  "A parent starts a slow subagent, then its model gives SECOND-REPLY; REENTER
(a function of the run) drives it again and that generate fails. → the
subagent's status then."
  (with-agent-loop
    (let* ((agent (make-ai-agent
                   :name "lead"
                   :backend (make-mock-llm-backend
                             :handler (%scripted
                                       (%call "c1" "subagent" (%spawn-args "helper" "dig"))
                                       second-reply
                                       (lambda () (error 'llm-error :message "broken"))))
                   :tools (list (make-subagent-tool
                                 (list (make-ai-agent :name "helper" :backend (%slow-echo 1))))
                                (make-function-tool :name "ask" :approval-required-p t
                                                    :handler (lambda (args)
                                                               (declare (ignore args)) "ok")))
                   :settings (make-agent-settings
                              :timeout 10 :extra (list :subagents-on-finish :detach))))
           (run (run-ai-agent agent "go"))
           (failed (handler-case (progn (funcall reenter run) nil)
                     (error () t))))
      (and failed (subagent-task-status (find-subagent-task run "sub-1"))))))

(deftest a-failed-resume-cancels-the-subagents
  (ok (eq :canceled
          (%status-after-a-late-failure
           (%call "c2" "ask" "{}")
           (lambda (run)
             (approve-invocation run (first (agent-run-pending run)))
             (resume-ai-agent run))))))

(deftest a-failed-continue-cancels-the-subagents
  (ok (eq :canceled
          (%status-after-a-late-failure
           (%resp "started it")
           (lambda (run) (continue-ai-agent run "more"))))))

;;; --- #97: CONTINUE at the step limit raises it for that run only ---

(deftest max-steps-continue-leaves-the-settings-alone
  (with-agent-loop
    (let* ((calls 0)
           (agent (make-ai-agent
                   :name "x"
                   :backend (make-mock-llm-backend
                             :handler (lambda (b turns &key &allow-other-keys)
                                        (declare (ignore b turns))
                                        (incf calls)
                                        (%call "c1" "t" "{}")))
                   :tools (list (make-function-tool
                                 :name "t"
                                 :handler (lambda (args) (declare (ignore args)) "ok")))
                   :settings (make-agent-settings
                              :max-steps 1 :timeout 10 :extra '(:max-steps-wrap-up nil))))
           (left 1))
      (handler-bind ((agent-max-steps (lambda (c)
                                        (when (plusp left)
                                          (decf left)
                                          (continue c)))))
        (run-ai-agent agent "hi"))
      (ok (= 2 calls) "one step more than the limit")
      (ok (eql 1 (agent-settings-max-steps (ai-agent-settings agent))))
      (setf calls 0)
      (run-ai-agent agent "again")
      (ok (= 1 calls) "a later run keeps the agent's limit"))))

;;; --- #99: a timeout ends the run it was waiting for ---

(deftest a-timed-out-run-is-canceled-and-does-not-touch-the-next-await
  (with-agent-loop
    (let* ((calls 0)
           (events '())
           (slow (make-ai-agent
                  :name "slow"
                  :backend (make-mock-llm-backend
                            :handler (lambda (b turns &key &allow-other-keys)
                                       (declare (ignore b turns))
                                       (incf calls)
                                       (sleep 0.3)
                                       (%call "c1" "t" "{}")))
                  :tools (list (make-function-tool
                                :name "t"
                                :handler (lambda (args) (declare (ignore args)) "ok")))
                  :settings (make-agent-settings :timeout 0.1)))
           (timed-out nil))
      (ok (signals (run-ai-agent slow "hi"
                                 :on-event (lambda (kind payload)
                                             (when (eq kind :started) (setf timed-out payload))
                                             (push kind events)))
                   'agent-timeout))
      (let ((next (run-ai-agent (make-ai-agent :name "next" :backend (%slow-echo 0.8)) "hello")))
        (ok (agent-run-p next) "the second await returns its own run")
        (ok (equal "echo: hello" (and next (agent-run-text next)))))
      (ok (eq :canceled (agent-run-finish-reason timed-out)))
      (ok (= 1 calls) "no generate after the timeout")
      (ok (eq :finished (first events))))))

(deftest a-late-tool-result-does-not-touch-the-next-await
  (with-agent-loop
    (let ((finish nil))
      (let ((tool (make-function-tool :name "t" :async-p t
                                      :handler (lambda (args ok err)
                                                 (declare (ignore args err))
                                                 (setf finish ok)))))
        ;; Await a tool that never answers in time.
        (ok (signals (run-ai-agent
                      (make-ai-agent :name "x"
                                     :backend (make-mock-llm-backend
                                               :handler (%scripted (%call "c1" "t" "{}")))
                                     :tools (list tool)
                                     :settings (make-agent-settings :timeout 0.1))
                      "hi")
                     'agent-timeout)))
      (funcall finish "late")
      (ok (equal "echo: hello"
                 (agent-run-text
                  (run-ai-agent (make-ai-agent :name "next" :backend (%slow-echo 0.1))
                                "hello")))))))

;;; --- #100: an agent as a tool that does not finish ---

(defun %manager (child &rest responses)
  "An agent whose model calls CHILD (an agent called researcher), then answers
RESPONSES."
  (make-ai-agent :name "manager"
                 :backend (make-mock-llm-backend
                           :handler (apply #'%scripted
                                           (%call "c1" "researcher" "q") responses))
                 :tools (list child)
                 :settings (make-agent-settings :timeout 10)))

(deftest-parametrize nested-agent-that-pauses-is-a-tool-error
    ((handler)
     ((lambda (args) (declare (ignore args)) "ok")) ; :approval
     (nil))                                         ; :deferred
  (with-agent-loop
    (let* ((child (make-ai-agent
                   :name "researcher"
                   :backend (make-mock-llm-backend
                             :handler (%scripted (%call "n1" "fetch" "{}")))
                   :tools (list (make-function-tool :name "fetch" :handler handler
                                                    :approval-required-p t))))
           (run (run-ai-agent (%manager child (%resp "done")) "ask"))
           (inv (first (agent-run-invocations run))))
      (ok (eq :stop (agent-run-finish-reason run)))
      (ok (eq :error (agent-invocation-status inv)))
      (ok (agent-invocation-error-p inv))
      (ok (search "fetch" (agent-invocation-result inv))
          "the result names the call the child waits for"))))

(deftest canceling-a-run-cancels-its-nested-agent
  (with-agent-loop
    (let* ((calls 0)
           (parent nil)
           (child (make-ai-agent
                   :name "researcher"
                   :backend (make-mock-llm-backend
                             :handler (lambda (b turns &key &allow-other-keys)
                                        (declare (ignore b turns))
                                        (incf calls)
                                        (sleep 0.3)
                                        (%call "n1" "look" "{}")))
                   :tools (list (make-function-tool
                                 :name "look"
                                 :handler (lambda (args) (declare (ignore args)) "seen")))))
           (start (get-internal-real-time))
           (run (run-ai-agent
                 (%manager child (%resp "done")) "ask"
                 :on-event (lambda (kind payload)
                             (case kind
                               (:started (setf parent payload))
                               (:invocation
                                (when (eq :running (agent-invocation-status payload))
                                  (event-protocol:sleep*
                                   event-protocol:*event-backend*
                                   event-protocol:*event-loop* 0.1
                                   :callback (lambda () (cancel-agent-run parent))))))))))
      (ok (eq :canceled (agent-run-finish-reason run)))
      (ok (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 0.28)
          "without waiting for the child's generate")
      ;; Give a child that was not canceled the time to go on.
      (run-ai-agent (make-ai-agent :name "other" :backend (%slow-echo 0.6)) "wait")
      (ok (= 1 calls) "the child takes no further step"))))

(deftest a-canceled-nested-agent-runs-again-on-replay
  (with-agent-loop
    (let* ((journal (task-protocol:make-in-memory-journal))
           (parent nil)
           (child (lambda (delay)
                    (make-ai-agent :name "researcher" :backend (%slow-echo delay))))
           (run (run-ai-agent
                 (%manager (funcall child 0.5) (%resp "done")) "ask"
                 :durability (%dur journal "nested")
                 :on-event (lambda (kind payload)
                             (case kind
                               (:started (setf parent payload))
                               (:invocation
                                (when (eq :running (agent-invocation-status payload))
                                  (event-protocol:defer
                                      event-protocol:*event-backend*
                                      event-protocol:*event-loop*
                                    (lambda () (cancel-agent-run parent))))))))))
      (ok (eq :canceled (agent-run-finish-reason run)))
      (let ((again (run-ai-agent (%manager (funcall child 0) (%resp "done")) "ask"
                                 :durability (%dur journal "nested"))))
        (ok (equal "echo: q" (agent-invocation-result
                              (first (agent-run-invocations again))))
            "the cancel is not journaled as the tool's result")))))

;;; --- #106: finding the source of a call does not block the event loop ---

(defclass listing-probe ()
  ((threads :initform '() :accessor listing-probe-threads))
  (:documentation "A tool source with one tool, look, that notes the threads its
listing is read on (an MCP source makes a request there)."))

(defmethod list-agent-tools ((source listing-probe) &key context)
  (declare (ignore context))
  (push (bt:current-thread) (listing-probe-threads source))
  (list (make-llm-tool :name "look" :description "d")))

(defmethod tool-executable-p ((source listing-probe) name &key context)
  (declare (ignore context))
  (push (bt:current-thread) (listing-probe-threads source))
  (equal name "look"))

(defmethod invoke-tool-async ((source listing-probe) name arguments
                              &key context callback error-callback)
  (declare (ignore name arguments context error-callback))
  (funcall callback "seen")
  nil)

(deftest routing-a-tool-call-stays-off-the-loop
  (with-agent-loop
    (let* ((probe (make-instance 'listing-probe))
           (journal (task-protocol:make-in-memory-journal))
           (agent (make-ai-agent
                   :name "x"
                   :backend (make-mock-llm-backend
                             :handler (%scripted (%call "c1" "look" "{}")
                                                 (%call "c2" "no-such-tool" "{}")
                                                 (%resp "done")))
                   :tools (list probe)
                   :settings (make-agent-settings :timeout 10))))
      (flet ((check (run what)
               (testing what
                 (ok (eq :stop (agent-run-finish-reason run)))
                 (ok (equal "seen" (agent-invocation-result
                                    (first (agent-run-invocations run)))))
                 (ok (search "look" (agent-invocation-result
                                     (second (agent-run-invocations run))))
                     "an unknown name gets the list of tools")
                 (ok (listing-probe-threads probe))
                 (ok (not (member (bt:current-thread) (listing-probe-threads probe)))))
               (setf (listing-probe-threads probe) '())))
        (check (run-ai-agent agent "hi" :durability (%dur journal "route")) "live")
        (check (run-ai-agent agent "hi" :durability (%dur journal "route")) "replayed")))))

(define-condition listing-broken (error) ())

(defclass broken-after-the-first-listing (listing-probe) ())

(defmethod list-agent-tools :after ((source broken-after-the-first-listing) &key context)
  (declare (ignore context))
  (when (rest (listing-probe-threads source))
    (error 'listing-broken)))

(deftest a-failed-listing-while-routing-fails-the-run
  (with-agent-loop
    (let* ((calls 0)
           (agent (make-ai-agent
                   :name "x"
                   :backend (make-mock-llm-backend
                             :handler (lambda (b turns &key &allow-other-keys)
                                        (declare (ignore b turns))
                                        (incf calls)
                                        (%call "c1" "look" "{}")))
                   :tools (list (make-instance 'broken-after-the-first-listing))
                   :settings (make-agent-settings :timeout 10))))
      (ok (signals (run-ai-agent agent "hi") 'listing-broken))
      (ok (= 1 calls) "the model's answer is not asked for again"))))
