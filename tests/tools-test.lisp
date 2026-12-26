(in-package #:ai-agent-protocol/tests)

;;; #89: DEFINE-TOOL, DECODE-TOOL-ARGUMENTS, SYNC-TOOL-SOURCE (src/tools.lisp)

(define-tool search-notes (:description "Search the notes.")
    ((query string :min-length 1 :description "Words to look for.")
     (max-results integer :minimum 1 :maximum 20 :default 5)
     (order (member :newest :oldest) :optional t)
     (tags (vector string) :optional t)
     (archived boolean :optional t))
  "A tool for the tests."
  (format nil "~s ~s ~s ~s ~s" query max-results order tags archived))

(define-tool (paint-tool colours seen) (:name "paint" :context context
                                        :approval-required-p t)
    ((colour string :enum colours)
     (accent string :optional t :enum (reverse colours)))
  (setf (car seen) context)
  (list colour accent))

(defun %tool-json (tool)
  (json-protocol:encode (llm-tool-parameters tool)))

(defun %tool-says (tool arguments)
  "The text of calling TOOL with ARGUMENTS, or of its TOOL-INPUT-ERROR."
  (handler-case (funcall (function-tool-handler tool) arguments)
    (tool-input-error (c) (tool-failure-message c))))

(deftest define-tool-writes-the-schema
  (let ((tool (search-notes)))
    (ok (typep tool 'typed-tool))
    (ok (equal "search_notes" (llm-tool-name tool)))
    (ok (equal "Search the notes." (llm-tool-description tool)))
    (ok (equal "A tool for the tests." (documentation 'search-notes 'function)))
    (ok (equalp (json-protocol:decode "{\"type\":\"object\",\"additionalProperties\":false,
                   \"required\":[\"query\"],\"properties\":{
                   \"query\":{\"type\":\"string\",\"minLength\":1,\"description\":\"Words to look for.\"},
                   \"max_results\":{\"type\":\"integer\",\"minimum\":1,\"maximum\":20,\"default\":5},
                   \"order\":{\"enum\":[\"newest\",\"oldest\"]},
                   \"tags\":{\"type\":\"array\",\"items\":{\"type\":\"string\"}},
                   \"archived\":{\"type\":\"boolean\"}}}")
                (json-protocol:decode (%tool-json tool))))))

(deftest-parametrize define-tool-binds-the-arguments
    ((arguments text)
     ("{\"query\":\"x\"}" "\"x\" 5 NIL NIL NIL")
     ("{\"query\":\"x\",\"max_results\":20,\"order\":\"oldest\",\"tags\":[\"a\"],\"archived\":true}"
      "\"x\" 20 :OLDEST #(\"a\") T")
     ;; null says nothing; an unknown member is ignored
     ("{\"query\":\"x\",\"max_results\":null,\"order\":null,\"why\":1}" "\"x\" 5 NIL NIL NIL"))
  (ok (equal text (%tool-says (search-notes) arguments))))

(deftest-parametrize define-tool-rejects-wrong-arguments
    ((arguments text)
     ("{}" "invalid arguments: query: required")
     ("" "invalid arguments: query: required")
     ("{\"query\":\"x\",\"max_results\":21}"
      "invalid arguments: max_results: number must be in [1, 20]")
     ("{\"query\":null}" "invalid arguments: query: ")
     ("[1]" "arguments must be a JSON object")
     ("{\"query\":" "arguments must be a JSON object"))
  (ok (uiop:string-prefix-p text (%tool-says (search-notes) arguments))))

(deftest define-tool-use-value-takes-other-arguments
  (let ((calls 0))
    (ok (equal "\"y\" 5 NIL NIL NIL"
               (handler-bind ((tool-input-error
                                (lambda (c)
                                  (use-value (if (= 1 (incf calls)) "{\"query\":1}" "{\"query\":\"y\"}")
                                             c))))
                 (funcall (function-tool-handler (search-notes)) "{}"))))
    (ok (= 2 calls) "the replacement is checked too")))

(deftest define-tool-run-time-choices
  (let* ((red (paint-tool '("red" "blue") (list nil)))
         (green (paint-tool '("green") (list nil))))
    (ok (search "\"enum\":[\"red\",\"blue\"]" (%tool-json red)))
    (ok (search "\"enum\":[\"blue\",\"red\"]" (%tool-json red)))
    (ok (search "\"enum\":[\"green\"]" (%tool-json green)) "each tool has its own")
    (ok (equal '("red" nil) (%tool-says red "{\"colour\":\"red\"}")))
    (ok (equal '("red" nil) (%tool-says red "{\"colour\":\"red\",\"accent\":\"\"}"))
        "an empty string for an optional choice says nothing")
    (ok (equal "unknown colour \"red\"; choose one of: green"
               (%tool-says green "{\"colour\":\"red\"}")))
    (ok (tool-needs-approval-p red "paint" "{}"))))

(deftest define-tool-runs-through-the-protocol
  (let ((seen (list nil)))
    (with-agent-loop
      (ok (equal "(red NIL)"
                 (invoke-tool (paint-tool '("red") seen) "paint" "{\"colour\":\"red\"}"
                              :context '(:run 1)))
          "a value that is no string is printed"))
    (ok (equal '(:run 1) (first seen)) "the body sees the context"))
  (let ((condition (nth-value 1 (%ts-call (search-notes) "search_notes" "{}"))))
    (ok (typep condition 'tool-input-error)))
  (ok (typep (nth-value 1 (%ts-call (search-notes) "other")) 'agent-unknown-tool-error)))

(deftest decode-tool-arguments-one-rule
  (let ((table (make-hash-table :test 'equal)))
    (ok (eq table (decode-tool-arguments table))))
  (dolist (blank (list nil "" (format nil " ~%")))
    (ok (zerop (hash-table-count (decode-tool-arguments blank)))))
  (ok (equal 1 (gethash "a" (decode-tool-arguments "{\"a\":1}"))))
  (dolist (wrong '("[1,2]" "nope" 12 (:query "x")))
    (ok (signals (decode-tool-arguments wrong) 'tool-input-error)))
  ;; No backend selected: json-protocol's built-in one reads them.
  (let ((json-protocol:*json-backend* nil))
    (ok (equal 1 (gethash "a" (decode-tool-arguments "{\"a\":1}"))))))

(defclass %clock-source (sync-tool-source) ())

(defmethod call-tool ((source %clock-source) name arguments &key context)
  (declare (ignore context))
  (cond ((equal name "thread") (bordeaux-threads:current-thread))
        ((equal name "echo") (gethash "text" (decode-tool-arguments arguments)))
        (t (call-next-method))))

(deftest sync-tool-source-calls-on-a-worker
  (let ((source (make-instance '%clock-source)))
    (ok (equal "hi" (%ts-call source "echo" "{\"text\":\"hi\"}")))
    (ok (string/= (princ-to-string (bordeaux-threads:current-thread))
                  (%ts-call source "thread")))
    (ok (typep (nth-value 1 (%ts-call source "echo" "[]")) 'tool-input-error))
    (ok (typep (nth-value 1 (%ts-call source "nope")) 'agent-unknown-tool-error))))
