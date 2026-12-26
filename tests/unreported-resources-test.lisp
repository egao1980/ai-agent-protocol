(in-package #:ai-agent-protocol/tests)

;;; A call that reports the resource "*" may touch anything (#118): deny and ask
;;; rules of the tool apply whatever their resource pattern, unless a later rule
;;; whose pattern covers "*" decides otherwise. Allow rules match as before.

(deftest-parametrize unreported-resources-effect
    ((rules action want index)
     ('(("read" "secret/*" :deny)) "read" :deny 0)
     ('(("read" "secret/*" :ask)) "read" :ask 0)
     ('(("read" "src/*" :allow)) "read" nil nil)
     ('(("read" "*" :allow) ("read" "secret/*" :deny)) "read" :deny 1)
     ('(("*" "*" :allow) ("*" "secret/*" :deny)) "read" :deny 1)
     ;; A later rule on every resource decides.
     ('(("read" "secret/*" :deny) ("read" "*" :allow)) "read" :allow 1)
     ('(("read" "secret/*" :deny) ("*" "*" :ask)) "read" :ask 1)
     ;; A later narrow rule does not loosen: the call may touch either.
     ('(("read" "secret/*" :deny) ("read" "docs/*" :ask)) "read" :deny 0)
     ('(("read" "secret/*" :deny) ("read" "src/*" :allow)) "read" :deny 0)
     ('(("read" "*" :deny) ("read" "docs/*" :ask)) "read" :deny 0)
     ('(("read" "*" :ask) ("read" "src/*" :allow)) "read" :ask 0)
     ;; Another tool's rules.
     ('(("write" "secret/*" :deny)) "read" nil nil)
     ('(("read" "*" :allow) ("write" "secret/*" :deny)) "read" :allow 0))
  (let ((rules (apply #'%rules rules)))
    (dolist (resources '(("*") nil))
      (multiple-value-bind (effect rule) (permission-rules-effect rules action resources)
        (ok (eq want effect))
        (ok (eq (and index (nth index rules)) rule))))))

(deftest unreported-resources-among-reported-ones
  (let ((rules (%rules '("read" "*" :allow) '("read" "secret/*" :deny))))
    (ok (eq :allow (permission-rules-effect rules "read" '("src/a"))))
    (ok (eq :deny (permission-rules-effect rules "read" '("src/a" "*"))))))

(defun %read-agent (ran permissions &rest tool-options)
  "Agent whose model reads secret/key once with a tool made with TOOL-OPTIONS."
  (make-ai-agent
   :name "reader"
   :backend (make-mock-llm-backend
             :handler (%one-shot-tools
                       (list (make-llm-tool-call-part
                              :id "c1" :name "read"
                              :arguments "{\"path\":\"secret/key\"}"))
                       "ok"))
   :permissions permissions
   :tools (list (apply #'make-function-tool
                       :name "read"
                       :handler (lambda (args)
                                  (declare (ignore args))
                                  (setf (car ran) t)
                                  "text")
                       tool-options))))

(defmacro %quietly (&body body)
  `(handler-bind ((permission-resources-missing #'muffle-warning))
     ,@body))

(deftest unreported-resources-deny-says-what-is-missing
  (with-agent-loop
    (let* ((ran (list nil))
           (agent (%quietly (%read-agent ran '(("read" "*" :allow) ("read" "secret/*" :deny)))))
           (inv (%first-invocation (run-ai-agent agent "go")))
           (text (agent-invocation-result inv)))
      (ok (null (car ran)) "the tool did not run")
      (ok (eq :denied (agent-invocation-status inv)))
      (ok (search ":permission-resources" text))
      (ok (search "secret/*" text)))))

(deftest reported-resources-deny-as-before
  (with-agent-loop
    (let* ((ran (list nil))
           (agent (%read-agent ran '(("read" "*" :allow) ("read" "secret/*" :deny))
                               :permission-resources (constantly '("secret/key"))))
           (inv (%first-invocation (run-ai-agent agent "go"))))
      (ok (eq :denied (agent-invocation-status inv)))
      (ng (search ":permission-resources" (agent-invocation-result inv))))))

(deftest a-tool-that-touches-nothing-reports-its-own-name
  (with-agent-loop
    (let* ((ran (list nil))
           (agent (%read-agent ran '(("*" "secret/*" :deny))
                               :permission-resources (constantly '("read")))))
      (run-ai-agent agent "go")
      (ok (car ran)))))

(defun %missing-warnings (thunk)
  (let ((seen '()))
    (handler-bind ((permission-resources-missing
                     (lambda (c)
                       (push (cons (permission-resources-missing-tool c)
                                   (permission-rule-resource
                                    (permission-resources-missing-rule c)))
                             seen)
                       (muffle-warning c))))
      (funcall thunk))
    (nreverse seen)))

(deftest making-an-agent-warns-about-a-missing-reporter
  (flet ((warned (permissions &rest options)
           (%missing-warnings (lambda () (apply #'%read-agent (list nil) permissions options)))))
    (ok (equal '(("read" . "secret/*")) (warned '(("read" "secret/*" :deny)))))
    (ok (equal '(("read" . "secret/*")) (warned '(("*" "secret/*" :ask) ("*" "etc/*" :deny))))
        "once per tool")
    (ok (null (warned '(("read" "secret/*" :deny)) :permission-resources (constantly '("a")))))
    (ok (null (warned '(("read" "secret/*" :deny) ("read" "*" :allow)))))
    (ok (null (warned '(("read" "src/*" :allow)))))
    (ok (null (warned '(("write" "secret/*" :deny))))))
  (testing "registering a tool later"
    (let ((agent (make-ai-agent :name "a" :permissions '(("read" "secret/*" :deny)))))
      (ok (equal '(("read" . "secret/*"))
                 (%missing-warnings
                  (lambda ()
                    (define-agent-tool agent "read" () (args) args))))))
    (let ((agent (make-ai-agent :name "a" :permissions '(("read" "secret/*" :deny)))))
      (ok (null (%missing-warnings
                 (lambda ()
                   (define-agent-tool agent "read"
                       (:permission-resources (constantly '("x")))
                       (args)
                     args))))))))
