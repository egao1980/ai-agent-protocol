(in-package #:ai-agent-protocol/tests)

;;; A tool that knows only part of what a call touches reports what it knows and
;;; "*" (#118, option c). A known resource a deny rule matches is denied. A deny
;;; rule that may match the unknown part asks.

(defparameter +partial+ '("bash:sh -c 'rm x'" "program:sh" "*")
  "What a shell tool reports for sh -c 'rm x'.")

;;; The table "Rule order" of the README, one row each: the effect for +PARTIAL+,
;;; the rule that decides, and the effect for ("*").
(deftest-parametrize partly-reported-resources
    ((rules partial index unreported)
     ('(("bash" "program:rm" :deny)) :ask 0 :deny)
     ('(("bash" "*" :allow) ("bash" "program:rm" :deny)) :ask 1 :deny)
     ;; "The ask wins over an allow" and "a later * rule decides" disagree: asks.
     ('(("bash" "program:rm" :deny) ("bash" "*" :allow)) :ask 0 :allow)
     ('(("bash" "*" :ask) ("bash" "program:rm" :deny)) :ask 1 :deny)
     ('(("bash" "program:rm" :deny) ("bash" "*" :ask)) :ask 0 :ask)
     ('(("bash" "*" :deny) ("bash" "program:rm" :deny)) :deny 0 :deny)
     ('(("bash" "program:rm" :deny) ("bash" "*" :deny)) :deny 1 :deny)
     ('(("bash" "*" :allow) ("bash" "program:rm" :ask)) :ask 1 :ask)
     ('(("bash" "program:rm" :ask) ("bash" "*" :allow)) :allow 1 :allow)
     ;; A known resource.
     ('(("bash" "*" :allow) ("bash" "program:sh" :deny)) :deny 1 :deny)
     ('(("bash" "program:sh" :deny) ("bash" "*" :allow)) :allow 1 :allow)
     ('(("bash" "program:*" :deny) ("bash" "*" :allow)) :ask 0 :allow)
     ('(("bash" "program:sh" :allow)) nil nil nil)
     ('(("bash" "program:rm" :deny) ("bash" "bash:sh *" :allow)) :ask 0 :deny)
     ;; Another tool's rule.
     ('(("bash" "*" :allow) ("read" "secret/*" :deny)) :allow 0 :allow))
  (let ((rules (apply #'%rules rules)))
    (multiple-value-bind (effect rule) (permission-rules-effect rules "bash" +partial+)
      (ok (eq partial effect))
      (ok (eq (and index (nth index rules)) rule)))
    (ok (eq partial (permission-rules-effect rules "bash" (reverse +partial+)))
        "wherever the * stands")
    (ok (eq unreported (permission-rules-effect rules "bash" '("*"))))))

(deftest a-policy-list-treats-a-partial-list-the-same
  (flet ((effect (resource resources)
           (values (permission-policy-effect (list (list "bash" resource :deny))
                                             "bash" resources :allow))))
    (ok (eq :ask (effect "program:rm" +partial+)))
    (ok (eq :deny (effect "program:sh" +partial+)))
    (ok (eq :deny (effect "program:rm" '("*"))))))

;;; In a run

(defun %bash-agent (ran permissions &key (name "sheller") store)
  "Agent whose model runs sh -c 'rm x' once with a tool that reports +PARTIAL+ and
sets the car of RAN."
  (make-ai-agent
   :name name
   :backend (make-mock-llm-backend
             :handler (%one-shot-tools
                       (list (make-llm-tool-call-part
                              :id "b1" :name "bash"
                              :arguments "{\"command\":\"sh -c 'rm x'\"}"))
                       "ok"))
   :permissions permissions :permission-store store
   :tools (list (make-function-tool
                 :name "bash" :permission-resources (constantly +partial+)
                 :handler (lambda (args)
                            (declare (ignore args))
                            (setf (car ran) t)
                            "done")))))

(defparameter +ban+ '(("bash" "*" :allow) ("bash" "program:rm" :deny)))

(deftest a-possible-ban-is-asked-about-by-name
  (with-agent-loop
    (dolist (permissions (list +ban+ (reverse +ban+)
                               '(("bash" "*" :ask) ("bash" "program:rm" :deny))))
      (let* ((ran (list nil))
             (report nil)
             (run (handler-bind ((agent-approval-required
                                   (lambda (c) (setf report (princ-to-string c)))))
                    (run-ai-agent (%bash-agent ran permissions) "go")))
             (inv (%first-invocation run)))
        (ok (null (car ran)) "nobody answered: it did not run")
        (ok (eq :proposed (agent-invocation-status inv)) "the run waits")
        (ok (eq :deny (permission-rule-effect (agent-invocation-possible-deny inv))))
        (dolist (text (list report (agent-invocation-ask-reason inv)))
          (ok (search "program:rm" text) "it names the ban")
          (ok (search "cannot tell" text)))
        (ok (search "program:rm" (ag-ui-protocol:interrupt-message
                                  (ai-agent-protocol/ag-ui:invocation-interrupt inv))))
        (approve-invocation run inv)
        (resume-ai-agent run)
        (ok (car ran) "a person may approve it")))))

(deftest an-ordinary-ask-has-no-reason
  (with-agent-loop
    (let ((inv (%first-invocation
                (run-ai-agent (%bash-agent (list nil) '(("bash" "*" :ask))) "go"))))
      (ok (eq :proposed (agent-invocation-status inv)))
      (ok (null (agent-invocation-possible-deny inv)))
      (ok (null (agent-invocation-ask-reason inv))))))

(deftest a-policy-names-the-ban-in-an-ask
  (with-agent-loop
    (let* ((*permission-policy* '(("bash" "program:rm" :deny)))
           (inv (%first-invocation
                 (run-ai-agent (%bash-agent (list nil) '(("bash" "*" :ask))) "go"))))
      (ok (search "program:rm" (agent-invocation-ask-reason inv))))))

;;; "Always" allows ("bash" "*"), one of the resources: the ban still asks.
(deftest an-always-reply-does-not-silence-a-ban
  (with-agent-loop
    (let ((store (make-in-memory-permission-rule-store)))
      (dolist (always '(t nil))
        (let* ((ran (list nil))
               (run (run-ai-agent (%bash-agent ran +ban+ :store store) "go"))
               (inv (%first-invocation run)))
          (ok (null (car ran)))
          (ok (eq :proposed (agent-invocation-status inv)))
          (when always
            (approve-invocation run inv :always t)
            (resume-ai-agent run)
            (ok (car ran))))))))

(deftest a-known-ban-names-only-what-is-banned
  (with-agent-loop
    (let* ((ran (list nil))
           (inv (%first-invocation
                 (run-ai-agent (%bash-agent ran (append +ban+ '(("bash" "program:sh" :deny))))
                               "go")))
           (text (agent-invocation-result inv)))
      (ok (eq :denied (agent-invocation-status inv)))
      (ok (null (car ran)))
      (ok (search "program:sh" text))
      (ng (search ":permission-resources" text) "the tool did report it"))))

;;; Nobody can answer inside a nested agent or a background subagent: the parent
;;; gets a result, and the call does not run.

(deftest a-possible-ban-in-a-nested-agent-does-not-run
  (with-agent-loop
    (let* ((ran (list nil))
           (run (run-ai-agent (%manager (%bash-agent ran +ban+ :name "researcher") (%resp "done"))
                              "ask"))
           (inv (%first-invocation run)))
      (ok (eq :stop (agent-run-finish-reason run)))
      (ok (eq :error (agent-invocation-status inv)))
      (ok (null (car ran))))))

(deftest a-possible-ban-in-a-subagent-does-not-run
  (with-agent-loop
    (let* ((ran (list nil))
           (run (run-ai-agent
                 (make-ai-agent :name "lead" :backend (%parent-backend #'%one-spawn-plan)
                                :tools (list (make-subagent-tool
                                              (list (%bash-agent ran +ban+ :name "helper")))))
                 "go")))
      (ok (eq :paused (subagent-task-status (find-subagent-task run "sub-1"))))
      (ok (null (car ran))))))
