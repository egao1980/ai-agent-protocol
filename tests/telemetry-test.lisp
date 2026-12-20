(in-package #:ai-agent-protocol/tests)

(defun %tel-attr (attrs key)
  (loop for (k v) on attrs by #'cddr
        when (equal k key)
          return v))

(defun %tel-span (spans name)
  (find name spans :key #'telemetry-protocol:telemetry-span-name :test #'equal))

(defmacro with-recording-agent-telemetry (&body body)
  `(let ((telemetry-protocol:*telemetry-backend*
           (telemetry-protocol:make-recording-telemetry-backend))
         (telemetry-protocol:*tracer-provider* nil)
         (telemetry-protocol:*current-span* nil)
         (telemetry-protocol:*current-trace-id* nil))
     ,@body))

(deftest run-span-records-agent-name
  (with-recording-agent-telemetry
    (with-agent-loop
      (let* ((backend (make-mock-llm-backend))
             (agent (make-ai-agent :name "echo" :backend backend
                                   :instructions "Be brief."))
             (run (run-ai-agent agent "hi"))
             (span (%tel-span (telemetry-protocol:recorded-spans
                               telemetry-protocol:*telemetry-backend*)
                              "invoke_agent"))
             (attrs (and span (telemetry-protocol:telemetry-span-attributes span))))
        (ok (equal "echo: hi" (agent-run-text run)))
        (ok span)
        (ok (equal "invoke_agent"
                   (%tel-attr attrs telemetry-protocol:+gen-ai-operation-name+)))
        (ok (equal "echo"
                   (%tel-attr attrs telemetry-protocol:+gen-ai-agent-name+)))
        (ok (equal "mock"
                   (%tel-attr attrs telemetry-protocol:+gen-ai-request-model+)))))))

(deftest tool-span-records-tool-name
  (with-recording-agent-telemetry
    (with-agent-loop
      (let* ((backend (make-mock-llm-backend
                       :handler (%one-shot-tools
                                 (list (make-llm-tool-call-part
                                        :id "c1" :name "sum" :arguments "{}"))
                                 "3")))
             (agent (make-ai-agent :name "math" :backend backend)))
        (define-agent-tool agent "sum" (:description "add") (args)
          (declare (ignore args))
          "3")
        (let ((run (run-ai-agent agent "1+2")))
          (ok (equal "3" (agent-run-text run)))
          (let* ((spans (telemetry-protocol:recorded-spans
                         telemetry-protocol:*telemetry-backend*))
                 (run-span (%tel-span spans "invoke_agent"))
                 (tool (%tel-span spans "execute_tool"))
                 (attrs (and tool (telemetry-protocol:telemetry-span-attributes tool))))
            (ok run-span)
            (ok tool)
            (ok (equal "execute_tool"
                       (%tel-attr attrs telemetry-protocol:+gen-ai-operation-name+)))
            (ok (equal "sum"
                       (%tel-attr attrs telemetry-protocol:+gen-ai-tool-name+)))
            (ok (equal (telemetry-protocol:telemetry-span-trace-id run-span)
                       (telemetry-protocol:telemetry-span-trace-id tool)))
            (ok (equal (telemetry-protocol:telemetry-span-id run-span)
                       (telemetry-protocol:telemetry-span-parent-id tool)))))))))

;;; #59: context follows work off the loop.

(defun %tel-spans ()
  (telemetry-protocol:recorded-spans telemetry-protocol:*telemetry-backend*))

(defun %one-trace-p (spans)
  "Every span in SPANS shares the root invoke_agent's trace; all but the
root have a parent among SPANS."
  (let* ((root (find-if (lambda (s)
                          (null (telemetry-protocol:telemetry-span-parent-id s)))
                        spans))
         (trace (and root (telemetry-protocol:telemetry-span-trace-id root)))
         (ids (mapcar #'telemetry-protocol:telemetry-span-id spans)))
    (and root
         (equal "invoke_agent" (telemetry-protocol:telemetry-span-name root))
         (= 1 (count-if (lambda (s)
                          (null (telemetry-protocol:telemetry-span-parent-id s)))
                        spans))
         (every (lambda (s)
                  (and (equal trace (telemetry-protocol:telemetry-span-trace-id s))
                       (or (eq s root)
                           (member (telemetry-protocol:telemetry-span-parent-id s)
                                   ids :test #'equal))))
                spans))))

(defun %span-names (spans)
  (mapcar #'telemetry-protocol:telemetry-span-name spans))

(deftest model-and-tool-spans-share-the-run-trace
  ;; LET-bound recording backend: the worker thread must see it too.
  (with-recording-agent-telemetry
    (with-agent-loop
      (let* ((reply (%one-shot-tools '((:id "c1" :name "sum")) "3"))
             (backend (make-mock-llm-backend
                       :handler (lambda (&rest args)
                                  (telemetry-protocol:record-metric
                                   telemetry-protocol:*telemetry-backend* "model.calls" 1)
                                  (apply reply args))))
             (agent (make-ai-agent :name "math" :backend backend)))
        (define-agent-tool agent "sum" (:description "add") (args)
          (declare (ignore args))
          (telemetry-protocol:with-span ("inside_tool") "3"))
        (let ((run (telemetry-protocol:with-telemetry-attributes
                       ("tenant.id" "sales" "session.id" "s1")
                     (run-ai-agent agent "1+2"))))
          (ok (equal "3" (agent-run-text run)))
          (let* ((spans (%tel-spans))
                 (names (%span-names spans))
                 (tool (%tel-span spans "execute_tool"))
                 (inner (%tel-span spans "inside_tool")))
            (ok (= 1 (count "invoke_agent" names :test #'equal)))
            (ok (<= 2 (count-if-not (lambda (n)
                                      (member n '("invoke_agent" "execute_tool"
                                                  "inside_tool")
                                              :test #'equal))
                                    names))
                "two model calls recorded")
            (ok (%one-trace-p spans) "one trace, every span parented")
            (dolist (span spans)
              (let ((attrs (telemetry-protocol:telemetry-span-attributes span)))
                (ok (equal "sales" (%tel-attr attrs "tenant.id")))
                (ok (equal "s1" (%tel-attr attrs "session.id")))))
            (let ((metrics (telemetry-protocol:recorded-metrics
                            telemetry-protocol:*telemetry-backend*)))
              (ok (= 2 (count "model.calls" metrics :test #'equal
                                                    :key #'telemetry-protocol:telemetry-metric-name)))
              (dolist (point metrics)
                (let ((attrs (telemetry-protocol:telemetry-metric-attributes point)))
                  (ok (equal "sales" (%tel-attr attrs "tenant.id")))
                  (ok (null (%tel-attr attrs "session.id"))))))
            (ok (and tool inner
                     (equal (telemetry-protocol:telemetry-span-id tool)
                            (telemetry-protocol:telemetry-span-parent-id inner)))
                "a span in a sync tool handler is a child of execute_tool")))))))

(deftest subagent-run-is-a-child-span
  (with-recording-agent-telemetry
    (with-agent-loop
      (let* ((child (make-ai-agent :name "writer"
                                   :backend (make-mock-llm-backend :prefix "draft: ")))
             (parent (make-ai-agent
                      :name "lead"
                      :backend (make-mock-llm-backend
                                :handler (%one-shot-tools
                                          (list (make-llm-tool-call-part
                                                 :id "c1" :name "writer"
                                                 :arguments "go"))
                                          "done"))
                      :tools (list child))))
        (let ((run (run-ai-agent parent "start")))
          (ok (equal "done" (agent-run-text run)))
          (let* ((spans (%tel-spans))
                 (runs (remove "invoke_agent" spans
                               :key #'telemetry-protocol:telemetry-span-name
                               :test-not #'equal))
                 (tool (%tel-span spans "execute_tool"))
                 (child-span (find-if #'telemetry-protocol:telemetry-span-parent-id
                                      runs)))
            (ok (= 2 (length runs)) "one invoke_agent per run")
            (ok (%one-trace-p spans) "one trace, every span parented")
            (ok (and tool child-span
                     (equal (telemetry-protocol:telemetry-span-id tool)
                            (telemetry-protocol:telemetry-span-parent-id child-span)))
                "child invoke_agent is a child of execute_tool")))))))
