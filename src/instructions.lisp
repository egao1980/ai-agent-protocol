(in-package #:ai-agent-protocol)

;;; Lazily discovered, path-scoped instructions (steer-protocol 0.3).
;;;
;;; Configure with settings extra :instructions-discovery (a
;;; STEER:INSTRUCTION-DISCOVERY, a project root, or a plist for
;;; STEER:COERCE-INSTRUCTION-DISCOVERY; NIL turns it off), or give the agent an
;;; instruction-discovery as :steering. Each run works on its own copy.
;;;
;;; Before each generate the loop takes the paths that finished tool
;;; invocations named (TOOL-INSTRUCTION-PATHS), asks the discovery for
;;; instruction files not yet in context, and appends them as one turn
;;; (AGENT-INSTRUCTIONS-TURN). A :compacted event forgets what was injected and
;;; re-injects it before the next generate.

(defparameter *instruction-path-keys*
  '("path" "file_path" "filePath" "file" "filename" "paths" "files"
    "directory" "dir" "cwd" "notebook_path")
  "Tool argument keys whose string values name paths, for the default
TOOL-INSTRUCTION-PATHS.")

(defun %default-instruction-paths (source name arguments context)
  "TOOL-INSTRUCTION-PATHS' default: path-like TOOL-PERMISSION-RESOURCES plus
the path values in ARGUMENTS."
  (remove-duplicates
   (remove-if-not #'%path-like-p
                  (append (tool-permission-resources source name arguments
                                                     :context context)
                          (%argument-paths arguments)))
   :test #'equal :from-end t))

(defgeneric tool-instruction-paths (source name arguments &key context)
  (:documentation "→ list of path strings a call of NAME on SOURCE with
ARGUMENTS reads or touches, for instruction discovery. Default: the
TOOL-PERMISSION-RESOURCES that look like paths, plus string values of
*INSTRUCTION-PATH-KEYS* in ARGUMENTS (a JSON object string, plist or hash
table).")
  (:method (source name arguments &key context)
    (%default-instruction-paths source name arguments context)))

(defun %path-like-p (s)
  (and (stringp s)
       (plusp (length s))
       (string/= s "*")
       (not (search "://" s))
       (notany (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) s)))

(defun %path-key-p (key)
  (member (substitute #\_ #\- (string key)) *instruction-path-keys*
          :test #'string-equal))

(defun %string-values (v)
  (cond ((stringp v) (list v))
        ((and (consp v) (every #'stringp v)) (copy-list v))
        ((and (vectorp v) (every #'stringp v)) (coerce v 'list))
        (t nil)))

(defun %argument-paths (arguments)
  (typecase arguments
    (string
     ;; JSON text through llm-protocol / json-protocol (no backend bound, or
     ;; not an object → no paths). #74: no private JSON scanner.
     (let ((parsed (try-parse-json-output arguments)))
       (and (hash-table-p parsed) (%argument-paths parsed))))
    (hash-table (loop for k being the hash-keys of arguments using (hash-value v)
                      when (and (or (stringp k) (symbolp k)) (%path-key-p k))
                        append (%string-values v)))
    (cons (and (evenp (length arguments))
               (loop for (k v) on arguments by #'cddr
                     when (and (symbolp k) (%path-key-p k))
                       append (%string-values v))))
    (t nil)))

;;; --- configuration ----------------------------------------------------------

(defun %configured-discovery (agent settings)
  (let* ((extra (agent-settings-extra settings))
         (cfg (if (and (listp extra) (member :instructions-discovery extra))
                  (getf extra :instructions-discovery)
                  (let ((steer (ai-agent-steering agent)))
                    (and (typep steer 'steer:instruction-discovery) steer)))))
    (cond ((null cfg) nil)
          ((eq cfg t) (steer:make-instruction-discovery (uiop:getcwd)))
          (t (steer:coerce-instruction-discovery cfg)))))

(defun %init-run-instructions (run)
  (let ((disc (%configured-discovery (agent-run-agent run) (agent-run-settings run))))
    (setf (agent-run-instructions run)
          (and disc (steer:copy-instruction-discovery disc)))))

;;; --- injection --------------------------------------------------------------

(defgeneric agent-instructions-turn (agent directives &key run)
  (:documentation "The turn that carries newly discovered instruction
DIRECTIVES into the conversation. Default: a user turn of
STEER:COMPILE-INSTRUCTIONS.")
  (:method ((agent ai-agent) directives &key run)
    (declare (ignore run))
    (user-turn (steer:compile-instructions directives))))

(defun %new-invocation-paths (run)
  (let ((paths '()))
    (dolist (inv (agent-run-invocations run))
      (when (and (member (agent-invocation-status inv) '(:done :error) :test #'eq)
                 (not (member inv (agent-run-instructions-scanned run) :test #'eq)))
        (push inv (agent-run-instructions-scanned run))
        (let ((source (agent-invocation-source inv)))
          (unless (typep source 'ai-agent) ; handoffs touch no files
            (setf paths
                  (append paths
                          (tool-instruction-paths source
                                                  (agent-invocation-name inv)
                                                  (agent-invocation-arguments inv)
                                                  :context (list :run run))))))))
    paths))

(defun %inject-instructions (run)
  "Append a turn with instructions the run's tool calls reached (and any a
compaction dropped). → the new directives."
  (let ((disc (agent-run-instructions run)))
    (when disc
      (let* ((paths (append (shiftf (agent-run-instructions-reinject run) nil)
                            (%new-invocation-paths run)))
             (new (multiple-value-bind (handled journaled)
                      (%journaled-instructions run)
                    (if handled
                        ;; Replay: the set the journal recorded, not the disk.
                        (steer:mark-instructions-injected disc journaled)
                        (let ((found (and paths (steer:discover-instructions disc paths))))
                          (%journal-instructions run found)
                          found)))))
        (when new
          (setf (agent-run-turns run)
                (append (agent-run-turns run)
                        (list (agent-instructions-turn (agent-run-agent run) new
                                                       :run run))))
          (%emit run :instructions new))
        new))))

(defun %instructions-compacted (run)
  "Compaction dropped injected turns: forget them and queue re-injection."
  (let ((disc (agent-run-instructions run)))
    (when disc
      (setf (agent-run-instructions-reinject run)
            (append (agent-run-instructions-reinject run)
                    (mapcar #'steer:steer-directive-path (steer:list-directives disc))))
      (steer:forget-instructions disc))))

;;; --- tool-source combinators: permission resources, instruction paths ------
;;; 0.18.0 (#49): wrappers answer these as they answer the other tool-source
;;; GFs, for the inner source's name of the tool, so a wrapper that only
;;; changes results keeps the inner permission resources (a skill(NAME) deny
;;; rule) and instruction paths. Defined here: both GFs exist by now.

(defmethod tool-permission-resources ((source wrapper-tool-source) name arguments &key context)
  (tool-permission-resources (tool-source-inner source) name arguments :context context))

(defmethod tool-permission-always-resources ((source wrapper-tool-source) name arguments
                                             &key context)
  (tool-permission-always-resources (tool-source-inner source) name arguments :context context))

(defmethod tool-instruction-paths ((source wrapper-tool-source) name arguments &key context)
  (tool-instruction-paths (tool-source-inner source) name arguments :context context))

(defmacro %define-renaming-delegates (class inner-name-form)
  "Methods of the three GFs on CLASS that ask for INNER-NAME-FORM (NAME as the
inner source knows it, or NIL when CLASS does not offer NAME). A name not
offered gets the GF's default answer."
  `(progn
     (defmethod tool-permission-resources ((source ,class) name arguments &key context)
       (let ((inner ,inner-name-form))
         (if inner
             (call-next-method source inner arguments :context context)
             (list "*"))))
     (defmethod tool-permission-always-resources ((source ,class) name arguments &key context)
       (let ((inner ,inner-name-form))
         (if inner
             (call-next-method source inner arguments :context context)
             (tool-permission-resources source name arguments :context context))))
     (defmethod tool-instruction-paths ((source ,class) name arguments &key context)
       (let ((inner ,inner-name-form))
         (if inner
             (call-next-method source inner arguments :context context)
             (%default-instruction-paths source name arguments context))))))

(%define-renaming-delegates prefixed-tool-source (%unprefix source name))

(%define-renaming-delegates renamed-tool-source (%renamed-inner source name))

(defmethod tool-permission-resources ((source combined-tool-source) name arguments &key context)
  (let ((src (%combined-owner source name context)))
    (if src
        (tool-permission-resources src name arguments :context context)
        (call-next-method))))

(defmethod tool-permission-always-resources ((source combined-tool-source) name arguments
                                             &key context)
  (let ((src (%combined-owner source name context)))
    (if src
        (tool-permission-always-resources src name arguments :context context)
        (call-next-method))))

(defmethod tool-instruction-paths ((source combined-tool-source) name arguments &key context)
  (let ((src (%combined-owner source name context)))
    (if src
        (tool-instruction-paths src name arguments :context context)
        (call-next-method))))
