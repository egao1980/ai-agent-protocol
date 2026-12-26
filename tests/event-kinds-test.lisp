(in-package #:ai-agent-protocol/tests)

;;; #92: a new kind of run event fails these tests until each consumer handles
;;; it or lists it as skipped.

(defun %kinds-handled (generic-function class)
  "The event kinds with a method of GENERIC-FUNCTION for CLASS and that kind."
  (remove-if-not (lambda (kind)
                   (find-method generic-function '()
                                (list (find-class class) (list 'eql kind) (find-class t))
                                nil))
                 (agent-event-kinds)))

(defun %same-kinds-p (a b)
  (null (set-exclusive-or a b)))

(deftest event-kinds-are-documented
  (let ((readme (uiop:read-file-string
                 (asdf:system-relative-pathname "ai-agent-protocol" "README.md")
                 :external-format :utf-8)))
    (dolist (kind (agent-event-kinds))
      (testing (string-downcase kind)
        (ok (plusp (length (agent-event-kind-payload kind))))
        (ok (plusp (length (agent-event-kind-documentation kind))))
        (ok (search (format nil "`:~(~a~)`" kind) readme) "in the README")))
    (ok (null (agent-event-kind-documentation :no-such-kind)))))

(deftest ag-ui-encodes-or-skips-every-event-kind
  (ok (%same-kinds-p (set-difference (agent-event-kinds)
                                     ;; no AG-UI event says this
                                     '(:retry :compacted :wrap-up :continuation :truncated
                                       :instructions :permission :permission-decision :guardrail
                                       :subagent :waiting :inbox :undelivered))
                     (%kinds-handled #'ai-agent-protocol/ag-ui:encode-agent-event t))))

(deftest telemetry-records-or-skips-every-event-kind
  (ok (%same-kinds-p (set-difference (agent-event-kinds)
                                     '(:part ; the response has it all
                                       :continuation :truncated :instructions))
                     (%kinds-handled #'observe-agent-run 'agent-run))))
