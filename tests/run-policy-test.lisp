(in-package #:ai-agent-protocol/tests)

;;; #114: *PERMISSION-POLICY* bound where a run is started holds for the whole
;;; run, whichever thread drives the loop and after the binding has ended.

(defparameter +no-edit+ '(("edit" "*" :deny)))

(defun %caller (name tool sources)
  "Agent NAME with SOURCES whose model calls TOOL once after each user turn."
  (let ((n 0))
    (make-ai-agent
     :name name :tools sources :permissions '(("*" "*" :allow))
     :backend (make-mock-llm-backend
               :handler (lambda (backend turns &key &allow-other-keys)
                          (declare (ignore backend))
                          (if (eq :user (llm-turn-role (car (last turns))))
                              (make-llm-response
                               :parts (list (make-llm-tool-call-part
                                             :id (format nil "~A-~D" name (incf n))
                                             :name tool :arguments "{}"))
                               :finish-reason :tool-use)
                              (make-llm-response
                               :parts (list (make-llm-text-part :text "ok"))
                               :finish-reason :stop)))))))

(defun %counting-edit (count)
  "Tool edit, which counts its runs in the car of COUNT."
  (make-function-tool :name "edit" :handler (lambda (args)
                                              (declare (ignore args))
                                              (incf (car count))
                                              "edited")))

(defun %drive-until (eb el done)
  (loop repeat 500
        until (funcall done)
        do (event-protocol:run eb el :stop-when-idle t)
           (sleep 0.01)))

(defun %statuses (run)
  (mapcar #'agent-invocation-status (agent-run-invocations run)))

(deftest-parametrize policy-bound-at-the-start-holds-for-the-run
    ((where) (:after-the-binding) (:on-another-thread))
  (with-agent-loop
    (let* ((count (list 0)) (events (list nil)) (run nil)
           (agent (%caller "coder" "edit" (list (%counting-edit count))))
           (done (lambda () run)))
      (let ((*permission-policy* +no-edit+))
        (run-ai-agent-async agent "go" :on-event (%events-into events)
                                       :callback (lambda (r) (setf run r)) :error-callback #'error))
      (ecase where
        (:after-the-binding (%drive-until eb el done))
        (:on-another-thread
         (bt:join-thread
          (bt:make-thread
           (lambda ()
             (event-protocol:with-event-backend (eb)
               (event-protocol:with-event-loop-var (el)
                 (%drive-until eb el done))))))))
      (ok (zerop (car count)) "the tool did not run")
      (ok (equal '(:denied) (%statuses run)))
      (ok (find :permission (car events) :key #'car) "the denial is an event"))))

(deftest policy-bound-at-the-start-holds-in-a-nested-agent
  (with-agent-loop
    (let* ((count (list 0)) (run nil)
           (child (%caller "child" "edit" (list (%counting-edit count))))
           (agent (%caller "manager" "child" (list child))))
      (let ((*permission-policy* +no-edit+))
        (run-ai-agent-async agent "go" :callback (lambda (r) (setf run r)) :error-callback #'error))
      (%drive-until eb el (lambda () run))
      (ok (equal '(:done) (%statuses run)) "the child ran")
      (ok (zerop (car count)) "its tool did not"))))

(deftest policy-bound-at-the-start-holds-in-a-subagent
  (with-agent-loop
    (let* ((count (list 0)) (run nil) (child-run nil)
           (child (%caller "child" "edit" (list (%counting-edit count))))
           (agent (make-ai-agent :name "parent" :backend (make-mock-llm-backend))))
      (let ((*permission-policy* +no-edit+))
        (run-ai-agent-async agent "go" :callback (lambda (r) (setf run r)) :error-callback #'error))
      (%drive-until eb el (lambda () run))
      (setf child-run (subagent-task-run (start-subagent run child "go")))
      (%drive-until eb el (lambda () (agent-run-finish-reason child-run)))
      (ok (equal '(:denied) (%statuses child-run)))
      (ok (zerop (car count))))))

(deftest policy-stays-with-a-continued-run
  (with-agent-loop
    (let* ((count (list 0)) (run nil)
           (agent (%caller "coder" "edit" (list (%counting-edit count)))))
      (flet ((continued (policy)
               (let ((previous run))
                 (setf run nil)
                 (let ((*permission-policy* policy))
                   (continue-ai-agent-async previous "again"
                                            :callback (lambda (r) (setf run r)) :error-callback #'error))
                 (%drive-until eb el (lambda () run)))))
        (let ((*permission-policy* +no-edit+))
          (run-ai-agent-async agent "go" :callback (lambda (r) (setf run r)) :error-callback #'error))
        (%drive-until eb el (lambda () run))
        (testing "no binding: the one it was started with"
          (continued nil)
          (ok (zerop (car count))))
        (testing "a new binding replaces it"
          (continued '(("other" "*" :deny)))
          (ok (= 1 (car count))))))))

(deftest the-current-policy-still-applies
  (with-agent-loop
    (let* ((count (list 0)) (run nil)
           (agent (%caller "coder" "edit" (list (%counting-edit count)))))
      (let ((*permission-policy* '(("other" "*" :deny))))
        (run-ai-agent-async agent "go" :callback (lambda (r) (setf run r)) :error-callback #'error))
      (let ((*permission-policy* +no-edit+))
        (%drive-until eb el (lambda () run)))
      (ok (zerop (car count)))
      (ok (equal '(:denied) (%statuses run))))))

(deftest a-failing-policy-refuses
  (dolist (policy (list (lambda (action resources effect)
                          (declare (ignore action resources effect))
                          (error "no answer"))
                        (lambda (action resources effect)
                          (declare (ignore action resources effect))
                          :forbid)))
    (with-agent-loop
      (let* ((count (list 0)) (failure nil)
             (agent (%caller "coder" "edit" (list (%counting-edit count)))))
        (let ((*permission-policy* policy))
          (run-ai-agent-async agent "go" :error-callback (lambda (c) (setf failure c)) :callback #'identity))
        (%drive-until eb el (lambda () failure))
        (ok (typep failure 'error))
        (ok (zerop (car count)))))))
