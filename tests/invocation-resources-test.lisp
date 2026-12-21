(in-package #:ai-agent-protocol/tests)

;;; #80: AGENT-INVOCATION-PERMISSION-RESOURCES, the resources of the last
;;; permission decision the run took for an invocation before running it
;;; (the first check, or the re-check on an approval reply). Set before
;;; INVOKE-TOOL-ASYNC, so a tool reads it from (getf context :invocation).
;;; Denied invocations carry the resources their denial used.

(defclass resources-probe (wrapper-tool-source)
  ((seen :initform nil :accessor resources-probe-seen
         :documentation "One entry per invoke: (:ok RESOURCES) or (:error CONDITION)."))
  (:documentation "Wraps a tool; records what the invocation in the invoke
context says its permission resources are."))

(defmethod invoke-tool-async :before ((source resources-probe) name arguments
                                      &key context &allow-other-keys)
  (declare (ignore name arguments))
  (push (handler-case
            (list :ok (agent-invocation-permission-resources
                       (getf context :invocation)))
          (error (e) (list :error e)))
        (resources-probe-seen source)))

(defun %probe-agent (responses resources-fn &key permissions)
  "→ (values AGENT PROBE). The model answers RESPONSES in turn; edit's
permission resources are (funcall RESOURCES-FN arguments), read at each check."
  (let ((probe (make-instance 'resources-probe
                              :inner (make-function-tool
                                      :name "edit"
                                      :permission-resources resources-fn
                                      :handler (lambda (args)
                                                 (declare (ignore args))
                                                 "edited"))))
        (agent (make-ai-agent :name "coder"
                              :backend (make-mock-llm-backend
                                        :handler (%counting-handler (list 0) responses))
                              :permissions permissions)))
    (register-agent-tool agent probe)
    (values agent probe)))

(deftest invocation-permission-resources-is-exported
  (multiple-value-bind (symbol status)
      (find-symbol "AGENT-INVOCATION-PERMISSION-RESOURCES" "AI-AGENT-PROTOCOL")
    (ok symbol "the symbol exists in ai-agent-protocol")
    (ok (eq :external status) "and is exported")
    (ok (and symbol (fboundp symbol)) "and names a function")))

(deftest invocation-permission-resources-defaults-to-nil
  (ok (null (agent-invocation-permission-resources
             (make-agent-invocation :id "c1" :name "edit")))
      "make-agent-invocation: no permission check ran")
  (ok (null (agent-invocation-permission-resources
             (make-instance 'agent-invocation :id "c1" :name "edit")))
      "make-instance: no permission check ran"))

(deftest invocation-permission-resources-seen-by-an-allowed-tool
  (with-agent-loop
    (multiple-value-bind (agent probe)
        (%probe-agent (list (%calls-response (%edit-call "c1" "src/a.lisp"))
                            (%text-response "done"))
                      (lambda (args) (list (%path-of args) "extra/res"))
                      :permissions '(("edit" "*" :allow)))
      (let ((run (run-ai-agent agent "go")))
        (ok (eq :done (agent-invocation-status (%invocation run "c1"))))
        (ok (equal '((:ok ("src/a.lisp" "extra/res"))) (resources-probe-seen probe))
            "at invoke time the invocation holds what tool-permission-resources returned")
        (ok (equal '("src/a.lisp" "extra/res")
                   (agent-invocation-permission-resources (%invocation run "c1")))
            "the record keeps them after the run")))))

(deftest invocation-permission-resources-from-the-approval-recheck
  (with-agent-loop
    (let ((current (list "asked/res")))
      (multiple-value-bind (agent probe)
          (%probe-agent (list (%calls-response (%edit-call "c1" "src/a.lisp"))
                              (%text-response "done"))
                        (lambda (args) (declare (ignore args)) (copy-list current))
                        :permissions '(("edit" "*" :ask)))
        (let ((run (run-ai-agent agent "go")))
          (ok (eq :approval (agent-run-finish-reason run)))
          (ok (equal '("asked/res")
                     (agent-invocation-permission-resources (%invocation run "c1")))
              "the pending invocation holds the resources of the ask")
          ;; The source's answer changes between the ask and the reply.
          (setf current (list "approved/res"))
          (approve-invocation run (%invocation run "c1"))
          (let ((run2 (resume-ai-agent run)))
            (ok (eq :done (agent-invocation-status (%invocation run2 "c1"))))
            (ok (equal '((:ok ("approved/res"))) (resources-probe-seen probe))
                "the tool sees the resources of the approval-time re-check")))))))

(deftest invocation-permission-resources-on-a-denial
  (with-agent-loop
    (multiple-value-bind (agent probe)
        (%probe-agent (list (%calls-response (%edit-call "c1" "src/secret.lisp"))
                            (%text-response "done"))
                      (lambda (args) (list (%path-of args)))
                      :permissions '(("edit" "*" :deny)))
      (let* ((run (run-ai-agent agent "go"))
             (inv (%invocation run "c1")))
        (ok (eq :denied (agent-invocation-status inv)))
        (ok (null (resources-probe-seen probe)) "a denied tool is not invoked")
        (ok (equal '("src/secret.lisp") (agent-invocation-permission-resources inv))
            "the denied invocation carries the resources its denial used")))))
