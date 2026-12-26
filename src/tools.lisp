(in-package #:ai-agent-protocol)

;;; Tools from typed parameters (0.28.0, #89): DEFINE-TOOL, the argument
;;; decoder, and the mixin for sources whose tools are synchronous.

(defun %blank-p (text)
  (every (lambda (c) (member c '(#\Space #\Tab #\Return #\Newline))) text))

(defun decode-tool-arguments (arguments)
  "→ the hash table of a tool call's ARGUMENTS: a hash table as is, NIL or blank
text as an empty one, or the text of a JSON object. Anything else signals
TOOL-INPUT-ERROR. Without a JSON backend: TOOL-UNAVAILABLE."
  (cond
    ((hash-table-p arguments) arguments)
    ((or (null arguments) (and (stringp arguments) (%blank-p arguments)))
     (make-hash-table :test 'equal))
    ((not (stringp arguments))
     (error 'tool-input-error :message "arguments must be a JSON object"))
    ((null json-protocol:*json-backend*)
     (error 'tool-unavailable
            :message "no json-protocol backend is loaded to read the arguments"))
    (t
     (let ((parsed (try-parse-json-output arguments)))
       (unless (hash-table-p parsed)
         (error 'tool-input-error :message "arguments must be a JSON object"))
       parsed))))

;;; Synchronous sources

(defclass sync-tool-source () ()
  (:documentation "Mixin for a tool source with synchronous tools: specialize
CALL-TOOL, and INVOKE-TOOL-ASYNC runs it on a worker."))

(defgeneric call-tool (source name arguments &key context)
  (:documentation "Run the tool NAME of a SYNC-TOOL-SOURCE and return its result: a
string, an AGENT-TOOL-OUTPUT, or a value to print. Called on a worker thread.
Errors go to the caller's error callback; the default method signals
AGENT-UNKNOWN-TOOL-ERROR.")
  (:method (source name arguments &key context)
    (declare (ignore source arguments context))
    (error 'agent-unknown-tool-error :name name)))

(defmethod invoke-tool-async ((source sync-tool-source) name arguments
                              &key context callback error-callback)
  (%off-loop (lambda () (%tool-output (call-tool source name arguments :context context)))
             (or callback (lambda (v) (declare (ignore v))))
             (or error-callback #'error)))

;;; Parameters

(defstruct (%tool-parameters (:constructor %make-tool-parameters (schema names json)))
  "SCHEMA: the anonymous schema class. NAMES: its slots, in order. JSON: its JSON
Schema object."
  schema names json)

(defun %tool-parameters (slots)
  "The parameters SLOTS (schema-protocol slot forms) describe."
  (let* ((schema (schema-protocol:make-schema nil slots :extra :ignore :key-style :snake))
         (json (schema-protocol:emit-schema schema :format :json)))
    (remhash "$schema" json)
    (remhash "title" json)
    (%make-tool-parameters schema (mapcar #'first slots) json)))

(defun %copy-table (table)
  (let ((copy (make-hash-table :test 'equal)))
    (maphash (lambda (k v) (setf (gethash k copy) v)) table)
    copy))

(defun %parameter-key (parameters name)
  (let ((schema (%tool-parameters-schema parameters)))
    (schema-protocol:slot-wire-key (schema-protocol:schema-slot schema name) schema)))

(defun %parameters-json (parameters enums)
  "The JSON Schema of PARAMETERS, with the choices of ENUMS (an alist from
parameter names)."
  (let ((json (%tool-parameters-json parameters)))
    (when enums
      (let ((properties (%copy-table (gethash "properties" json))))
        (setf json (%copy-table json)
              (gethash "properties" json) properties)
        (loop for (name . choices) in enums
              for key = (%parameter-key parameters name)
              for property = (%copy-table (gethash key properties))
              do (setf (gethash "enum" property) (coerce choices 'vector)
                       (gethash key properties) property))))
    json))

(defun %given-arguments (parameters enums table)
  "TABLE without the members that say nothing: null, or an empty string for an
enum, when the parameter is not required. Checks ENUMS."
  (let ((schema (%tool-parameters-schema parameters))
        (given (%copy-table table)))
    (dolist (name (%tool-parameters-names parameters) given)
      (let* ((key (%parameter-key parameters name))
             (value (gethash key given))
             (enum (assoc name enums))
             (choices (cdr enum)))
        (cond
          ((and (not (schema-protocol:slot-is-required-p
                      (schema-protocol:schema-slot schema name)))
                (or (eq value :null)
                    (and enum (equal value "") (not (member "" choices :test #'equal)))))
           (remhash key given))
          ((and enum (nth-value 1 (gethash key given))
                (not (member value choices :test #'equal)))
           (error 'tool-input-error
                  :message (format nil "unknown ~a ~s; choose one of: ~{~a~^, ~}"
                                   key value choices))))))))

(defun %issues-text (condition)
  (format nil "invalid arguments: ~{~a~^; ~}"
          (mapcar (lambda (issue)
                    (format nil "~{~a~^.~}: ~a" (schema-protocol:schema-issue-path issue)
                            (schema-protocol:schema-issue-message issue)))
                  (schema-protocol:schema-validation-error-issues condition))))

(defun %parse-tool-arguments (parameters enums arguments)
  "The values of PARAMETERS in ARGUMENTS, in order, NIL for one not given.
Signals TOOL-INPUT-ERROR; the restart USE-VALUE takes other arguments."
  (loop
    (restart-case
        (let* ((table (%given-arguments parameters enums (decode-tool-arguments arguments)))
               (object (handler-case
                           (schema-protocol:parse (%tool-parameters-schema parameters) table)
                         (schema-protocol:schema-validation-error (c)
                           (error 'tool-input-error :message (%issues-text c))))))
          (return
           (loop for name in (%tool-parameters-names parameters)
                 collect (and (slot-boundp object name) (slot-value object name)))))
      (use-value (value)
        :report "Use other tool arguments."
        (setf arguments value)))))

;;; The tool

(defclass typed-tool (function-tool)
  ((typed-parameters :initarg :typed-parameters :reader %typed-parameters)
   (enums :initarg :enums :initform nil :reader %typed-enums)
   (body :initarg :body :reader %typed-body
         :documentation "(lambda (context &rest values)).")
   (on-loop :initarg :on-loop :initform nil :reader %typed-on-loop))
  (:documentation "A tool made by DEFINE-TOOL. Its handler takes the arguments of a
call, checks them and runs the body."))

(defun %call-typed-tool (tool arguments context)
  (apply (%typed-body tool) context
         (%parse-tool-arguments (%typed-parameters tool) (%typed-enums tool) arguments)))

(defmethod initialize-instance :after ((tool typed-tool) &key)
  (setf (llm-tool-parameters tool)
        (%parameters-json (%typed-parameters tool) (%typed-enums tool))
        (function-tool-handler tool)
        (lambda (arguments) (%call-typed-tool tool arguments nil))))

(defmethod invoke-tool-async ((tool typed-tool) name arguments
                              &key context callback error-callback)
  (let ((ok (or callback (lambda (v) (declare (ignore v)))))
        (err (or error-callback #'error)))
    (flet ((call () (%tool-output (%call-typed-tool tool arguments context))))
      (cond
        ((not (equal name (llm-tool-name tool))) (call-next-method))
        ((%typed-on-loop tool)
         (multiple-value-bind (value condition)
             (handler-case (call) (tool-failure (c) (values nil c)))
           (%call-on-loop (lambda ()
                            (if condition (funcall err condition) (funcall ok value))))))
        (t (%off-loop #'call ok err))))))

(defun %split-enum (parameter)
  "→ PARAMETER without :ENUM, and its form, and whether it has one."
  (destructuring-bind (name type &rest options) parameter
    (loop with enum = nil and enum-p = nil
          for (key value) on options by #'cddr
          if (eq key :enum) do (setf enum value enum-p t)
            else append (list key value) into rest
          finally (return (values (list* name type rest) enum enum-p)))))

(defmacro define-tool (constructor (&rest options &key name description context
                                                    on-loop (class ''typed-tool)
                                    &allow-other-keys)
                       (&rest parameters) &body body)
  "Define the function CONSTRUCTOR, a symbol or (symbol . lambda-list), that
returns a tool. The JSON Schema and the checked bindings of BODY both come from
PARAMETERS, schema-protocol slot forms (name type . options):

  (define-tool search-notes (:description \"Search the notes.\")
      ((query string :min-length 1 :description \"Words to look for.\")
       (max-results integer :minimum 1 :maximum 20 :default 5))
    (find-notes query max-results))

  :tools (list (search-notes))

The model sees snake_case names. A parameter without :OPTIONAL or :DEFAULT is
required; one not given is NIL. :ENUM takes a form, evaluated in CONSTRUCTOR,
for choices known only then. Wrong arguments signal TOOL-INPUT-ERROR with the
restart USE-VALUE. A string first in BODY documents CONSTRUCTOR.

OPTIONS: :NAME (default: the symbol in snake_case), :DESCRIPTION, :CONTEXT (a
variable for the run context), :CLASS (a subclass of TYPED-TOOL), and :ON-LOOP. When
that is true BODY runs on the event loop's thread: it must not block, and an error
that is no TOOL-FAILURE fails the run. Any other option is an initarg of the class,
such as :APPROVAL-REQUIRED-P. All are evaluated in CONSTRUCTOR except :CONTEXT."
  (destructuring-bind (function . lambda-list)
      (if (consp constructor) constructor (list constructor))
    (let ((slots '())
          (enums '())
          (documentation (and (stringp (first body)) (rest body) (list (pop body))))
          (context-var (or context (gensym "CONTEXT"))))
      (dolist (parameter parameters)
        (multiple-value-bind (slot enum enum-p) (%split-enum parameter)
          (push slot slots)
          (when enum-p
            (push `(cons ',(first slot) (coerce ,enum 'list)) enums))))
      (setf slots (nreverse slots))
      `(defun ,function ,lambda-list
         ,@documentation
         (make-instance
          ,class
          :name ,(or name (substitute #\_ #\- (string-downcase function)))
          :description ,description
          :on-loop ,on-loop
          :typed-parameters (load-time-value (%tool-parameters ',slots) t)
          :enums (list ,@(nreverse enums))
          :body (lambda (,context-var ,@(mapcar #'first slots))
                  ,@(unless context `((declare (ignore ,context-var))))
                  ,@body)
          ,@(loop for (key value) on options by #'cddr
                  unless (member key '(:name :description :context :on-loop :class))
                    append (list key value)))))))
