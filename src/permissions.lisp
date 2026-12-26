(in-package #:ai-agent-protocol)

;;; Permission rules (opencode v2 shape). A rule is {action, resource, effect}:
;;; ACTION globs the tool name, RESOURCE globs one string the call touches
;;; (a path, a command; TOOL-PERMISSION-RESOURCES derives them). Layers are
;;; concatenated lowest first (agent, then run settings) and the LAST matching
;;; rule wins. With several resources a deny on any wins, then an ask. No rule
;;; matches → the tool's own default (TOOL-NEEDS-APPROVAL-P → :ask, else
;;; :allow). The resource "*" alone (a tool that reports none) means any
;;; resource: asks and denies on narrower patterns apply to it too. "*" next to
;;; others is what the tool cannot name: a deny that may concern it asks (#118).
;;; A policy layer on top may only tighten (allow → ask/deny, ask → deny). :ask
;;; is the existing approval pause; :deny is a TOOL-PERMISSION-DENIED tool
;;; result, not an abort.

(deftype permission-effect ()
  '(member :allow :ask :deny))

(defclass permission-rule ()
  ((action :initarg :action :reader permission-rule-action :initform "*")
   (resource :initarg :resource :reader permission-rule-resource :initform "*")
   (effect :initarg :effect :reader permission-rule-effect)
   (feedback :initarg :feedback :reader permission-rule-feedback :initform nil
             :documentation "Text the model sees when this rule denies a call
(what to do instead)."))
  (:documentation "One permission rule. ACTION and RESOURCE are whole-value
globs: * is any run of characters (including /), ? is one character."))

(defmethod print-object ((rule permission-rule) stream)
  (print-unreadable-object (rule stream :type t)
    (format stream "~s ~s ~s" (permission-rule-action rule)
            (permission-rule-resource rule) (permission-rule-effect rule))))

(defun make-permission-rule (action resource effect &key feedback)
  "Rule letting (:allow), pausing (:ask) or refusing (:deny) tool ACTION on
RESOURCE. FEEDBACK (deny only) tells the model what to do instead."
  (check-type action string)
  (check-type resource string)
  (check-type effect permission-effect)
  (check-type feedback (or null string))
  (make-instance 'permission-rule :action action :resource resource
                                  :effect effect :feedback feedback))

(defun permission-rule-p (x)
  (typep x 'permission-rule))

(defun coerce-permission-rule (x)
  "A PERMISSION-RULE, or a list (action resource effect &key feedback)."
  (cond
    ((permission-rule-p x) x)
    ((and (consp x) (stringp (first x)))
     (destructuring-bind (action resource effect &key feedback) x
       (make-permission-rule action resource effect :feedback feedback)))
    (t (error 'agent-error :message (format nil "not a permission rule: ~s" x)))))

(defun coerce-permission-rules (x)
  "List of PERMISSION-RULEs from NIL, one rule, one rule list, or a list of
either."
  (cond
    ((null x) nil)
    ((permission-rule-p x) (list x))
    ((and (consp x) (stringp (first x))) (list (coerce-permission-rule x)))
    ((listp x) (mapcar #'coerce-permission-rule x))
    (t (error 'agent-error :message (format nil "not permission rules: ~s" x)))))

;;; --- matching ---------------------------------------------------------------

(defun glob-match-p (pattern string)
  "T when PATTERN matches all of STRING: * any run (including /), ? one
character, everything else literal. Linear time (one backtrack point)."
  (declare (type string pattern string))
  (let ((plen (length pattern))
        (slen (length string))
        (p 0) (s 0) (star nil) (mark 0))
    (declare (type fixnum plen slen p s mark))
    (loop
      (cond
        ((< s slen)
         (cond
           ((and (< p plen) (char= (char pattern p) #\*))
            (setf star p mark s)
            (incf p))
           ((and (< p plen)
                 (or (char= (char pattern p) #\?)
                     (char= (char pattern p) (char string s))))
            (incf p) (incf s))
           (star
            (setf p (1+ star))
            (incf mark)
            (setf s mark))
           (t (return nil))))
        (t
         (loop while (and (< p plen) (char= (char pattern p) #\*))
               do (incf p))
         (return (= p plen)))))))

(defun permission-glob-match-p (pattern string)
  "T when glob PATTERN matches all of STRING. Backslashes count as slashes.
A pattern ending in \" *\" also matches the bare command (\"git status *\"
matches \"git status\")."
  (let ((pattern (substitute #\/ #\\ pattern))
        (string (substitute #\/ #\\ string)))
    (or (glob-match-p pattern string)
        (let ((n (length pattern)))
          (and (> n 2)
               (string= " *" pattern :start2 (- n 2))
               (string= string pattern :end2 (- n 2)))))))

(defun permission-rule-matches-p (rule action resource)
  "T when RULE's action glob matches ACTION and its resource glob RESOURCE."
  (and (permission-glob-match-p (permission-rule-action rule) action)
       (permission-glob-match-p (permission-rule-resource rule) resource)))

(defun %effect-rank (effect)
  (ecase effect (:allow 0) (:ask 1) (:deny 2)))

(defun permission-rules-policy (rules)
  "RULES (as COERCE-PERMISSION-RULES reads them) as one policy-protocol policy:
the last rule that applies to a resource wins; across resources a forbid wins,
then an ask. A rule's id is its position."
  (policy:make-policy
   :name "permissions" :combining :last-match
   :rules (loop for rule in (coerce-permission-rules rules)
                for i from 0
                for effect = (permission-rule-effect rule)
                collect (list* (ecase effect (:allow 'permit) (:ask 'ask) (:deny 'forbid))
                               :id (princ-to-string i)
                               :action (permission-rule-action rule)
                               :resource (permission-rule-resource rule)
                               (and (permission-rule-feedback rule)
                                    (not (eq effect :allow))
                                    (list :feedback (permission-rule-feedback rule)))))))

(defun %decision-permission-effect (decision)
  (ecase (policy:decision-effect decision)
    (:permit :allow) (:ask :ask) (:forbid :deny) (:no-decision nil)))

(defun %narrow-rules (rules action known)
  "The asks and denies of RULES for ACTION that name specific resources and may
concern a call that reports \"*\": those after the last rule for ACTION whose
pattern covers \"*\". KNOWN, the other resources the call reports: the denies
before it too, and the denies come first. A deny on exactly one of KNOWN is left
out: the rules already decided that resource."
  (let* ((covering (position-if (lambda (rule) (permission-rule-matches-p rule action "*"))
                                rules :from-end t))
         (later (if covering (nthcdr (1+ covering) rules) rules)))
    (flet ((narrow (effects among)
             (remove-if-not
              (lambda (rule)
                (and (member (permission-rule-effect rule) effects)
                     (permission-glob-match-p (permission-rule-action rule) action)
                     (not (permission-rule-matches-p rule action "*"))))
              among))
           (decided-p (rule)
             (let ((resource (permission-rule-resource rule)))
               (and (notany (lambda (char) (find char "*?")) resource)
                    (member resource known :test #'equal)))))
      (if known
          (append (remove-if #'decided-p (narrow '(:deny) rules)) (narrow '(:ask) later))
          (narrow '(:ask :deny) later)))))

(defun %narrow-rules-policy (narrow rules partial)
  "The layer next to PERMISSION-RULES-POLICY for a call that reports \"*\": NARROW,
some of RULES, each on that resource; the strictest wins. PARTIAL: a deny asks,
since it may not concern the call. Ids as there."
  (policy:make-policy
   :name "unreported resources" :combining :forbid-overrides
   :rules (loop for rule in narrow
                collect (list* (if (and (eq :deny (permission-rule-effect rule)) (not partial))
                                   'forbid
                                   'ask)
                               :id (princ-to-string (position rule rules))
                               :action (permission-rule-action rule)
                               :resource '(:exact "*")
                               (and (permission-rule-feedback rule)
                                    (list :feedback (permission-rule-feedback rule)))))))

(defun permission-rules-effect (rules action resources)
  "→ (values EFFECT RULE DECISION). Per resource the last rule in RULES matching
ACTION and it wins; across RESOURCES a deny wins, then an ask, then allow.
EFFECT is NIL when no rule decides (some resource matched nothing and none asks
or denies). RULE is the rule that decided. DECISION is the policy-protocol
decision: POLICY-EXPLAIN says which rule and resource it was.
RESOURCES (\"*\") (also: none) means the call may touch anything: asks and denies
for ACTION then apply whatever their resource pattern, the strictest one first,
unless a later rule whose pattern covers \"*\" decides. \"*\" next to other
resources means the call touches more than those: a deny that matches none of
them gives :ASK, before or after an allow on \"*\", and RULE is that deny (#118)."
  (when rules
    (let* ((resources (or resources (list "*")))
           (partial (and (member "*" resources :test #'equal)
                         (remove "*" resources :test #'equal)))
           (narrow (and (member "*" resources :test #'equal)
                        (%narrow-rules rules action partial)))
           (base (permission-rules-policy rules))
           (extra (and narrow (%narrow-rules-policy narrow rules partial)))
           ;; of two equal effects the first layer's rule is the answer: the
           ;; possible ban of a partial list
           (policy (cond ((null narrow) base)
                         (partial (policy:make-layered-policy extra base))
                         (t (policy:make-layered-policy base extra))))
           (decision (policy:evaluate-policy
                      policy (list :action action :resources resources)))
           (effect (%decision-permission-effect decision)))
      (values effect
              (and effect
                   (nth (parse-integer (policy:policy-rule-id (policy:decision-rule decision)))
                        rules))
              decision))))

;;; --- resources ----------------------------------------------------------------

(defgeneric tool-permission-resources (source name arguments &key context)
  (:documentation "→ list of resource strings (paths, commands, URLs) a call of
NAME on SOURCE with ARGUMENTS touches; the permission rules match each. Default
is (\"*\"): the call may touch anything, so every ask and deny rule for the tool
applies to it. Specialize for a source, or give a FUNCTION-TOOL
:permission-resources. A tool that touches nothing reports its own name.")
  (:method (source name arguments &key context)
    (declare (ignore source name arguments context))
    (list "*"))
  (:method ((tool function-tool) name arguments &key context)
    (declare (ignore name context))
    (let ((fn (function-tool-permission-resources tool)))
      (or (and fn
               (let ((out (funcall fn arguments)))
                 (mapcar (lambda (r) (if (stringp r) r (princ-to-string r)))
                         (if (listp out) out (list out)))))
          (list "*")))))

(defun %warn-unreported-resources (agent tools)
  "Warn (PERMISSION-RESOURCES-MISSING) once per function tool of TOOLS without
:PERMISSION-RESOURCES that a rule of AGENT on specific resources refuses or asks
about as a whole. A subclass may have its own method, so it is not checked."
  (dolist (tool tools)
    (when (and (member (type-of tool) '(function-tool typed-tool))
               (null (function-tool-permission-resources tool)))
      (let ((rule (first (%narrow-rules (ai-agent-permissions agent) (llm-tool-name tool) nil))))
        (when rule
          (warn 'permission-resources-missing :tool (llm-tool-name tool) :rule rule))))))

;;; --- policy -------------------------------------------------------------------

(defvar *permission-policy* nil
  "Global policy layer over every run: rules, a function or NIL. It can only
tighten the rules' effect (see PERMISSION-POLICY-EFFECT). A run keeps the one
bound where it was started, resumed or continued, on whatever thread its loop
runs; nested agents and subagents inherit it. The value bound where a call is
decided applies too.")

(defun %policy-effect (policy action resources effect)
  "PERMISSION-POLICY-EFFECT of a policy-protocol POLICY."
  (let* ((decision (policy:evaluate-policy
                    policy (list :action action :resources (or resources (list "*"))
                                 :context (list (list "effect" (string-downcase effect))))))
         (effect (%decision-permission-effect decision))
         (rule (policy:decision-rule decision))
         (resource (and rule (policy:policy-rule-resource rule))))
    (values effect
            (and effect rule
                 (make-permission-rule (policy:policy-rule-action rule)
                                       (if (stringp resource) resource (princ-to-string resource))
                                       effect
                                       :feedback (policy:decision-feedback decision)))
            decision)))

(defgeneric permission-policy-effect (policy action resources effect)
  (:documentation "→ (values EFFECT* RULE DECISION) the effect POLICY wants for
ACTION on RESOURCES when the rules decided EFFECT, or NIL for no opinion. The
caller keeps the stricter of EFFECT and EFFECT*, so a policy never loosens.
POLICY is NIL, a rule list, (lambda (action resources effect)), or a
policy-protocol policy or layered policy, which sees EFFECT as the context fact
(effect allow), (effect ask) or (effect deny).")
  (:method ((policy null) action resources effect)
    (declare (ignore action resources effect))
    nil)
  (:method ((policy permission-rule) action resources effect)
    (declare (ignore effect))
    (permission-rules-effect (list policy) action resources))
  (:method ((policy list) action resources effect)
    (declare (ignore effect))
    (permission-rules-effect (coerce-permission-rules policy) action resources))
  (:method ((policy function) action resources effect)
    (funcall policy action resources effect))
  (:method ((policy policy:policy) action resources effect)
    (%policy-effect policy action resources effect))
  (:method ((policy policy:layered-policy) action resources effect)
    (%policy-effect policy action resources effect)))

;;; --- saved rules: the "always" reply -------------------------------------------

(defclass permission-rule-store ()
  ()
  (:documentation "Where \"always\" approvals are saved, so a product can keep
them as project rules across runs. Specialize SAVE-PERMISSION-RULE and
LIST-PERMISSION-RULES. Saved rules only answer asks: a deny from any rule
layer or a policy still wins."))

(defgeneric save-permission-rule (store rule &key agent)
  (:documentation "Save RULE (an :allow from an \"always\" approval in a run of
AGENT) in STORE. → RULE. NIL STORE saves nothing.")
  (:method ((store null) rule &key agent)
    (declare (ignore agent))
    rule))

(defgeneric list-permission-rules (store &key agent)
  (:documentation "→ the PERMISSION-RULEs saved in STORE that apply to AGENT,
oldest first. Called on every ask, so cache in the store if reading is slow.")
  (:method ((store null) &key agent)
    (declare (ignore agent))
    nil))

(defclass in-memory-permission-rule-store (permission-rule-store)
  ((rules :initarg :rules :initform nil)
   (lock :initform (bt:make-lock "permission-rule-store")
         :reader %permission-store-lock))
  (:documentation "PERMISSION-RULE-STORE in a list, shared by every agent."))

(defun make-in-memory-permission-rule-store (&key rules)
  "Store holding RULES (rule objects or lists) to start with."
  (make-instance 'in-memory-permission-rule-store
                 :rules (coerce-permission-rules rules)))

(defun %same-rule-p (a b)
  (and (equal (permission-rule-action a) (permission-rule-action b))
       (equal (permission-rule-resource a) (permission-rule-resource b))
       (eq (permission-rule-effect a) (permission-rule-effect b))))

(defmethod save-permission-rule ((store in-memory-permission-rule-store) rule
                                 &key agent)
  (declare (ignore agent))
  (let ((rule (coerce-permission-rule rule)))
    (bt:with-lock-held ((%permission-store-lock store))
      (with-slots (rules) store
        (unless (find rule rules :test #'%same-rule-p)
          (setf rules (append rules (list rule))))))
    rule))

(defmethod list-permission-rules ((store in-memory-permission-rule-store)
                                  &key agent)
  (declare (ignore agent))
  (bt:with-lock-held ((%permission-store-lock store))
    (copy-list (slot-value store 'rules))))

(defgeneric tool-permission-always-resources (source name arguments &key context)
  (:documentation "→ resource globs an \"always\" approval of this call allows
from now on (one :allow rule each). Default: TOOL-PERMISSION-RESOURCES, the
exact resources. Specialize to widen, e.g. a shell command to \"git status *\".")
  (:method (source name arguments &key context)
    (tool-permission-resources source name arguments :context context)))

;;; --- deciding a call ------------------------------------------------------------

(defun %context-get (context key)
  (and (consp context) (getf context key)))

(defun %approved-rules (agent context)
  "Saved rules (the store) then this run's \"always\" rules."
  (append (list-permission-rules (or (%context-get context :permission-store)
                                     (ai-agent-permission-store agent))
                                 :agent agent)
          (%context-get context :approved-permissions)))

(defgeneric agent-permission (agent source name arguments &key context)
  (:documentation "→ (values EFFECT RULE RESOURCES DECISION) for AGENT calling
NAME on SOURCE. EFFECT is :ALLOW, :ASK or :DENY. Rules are AI-AGENT-PERMISSIONS
then CONTEXT :permissions (run settings); the last match wins. No match → the
source's default (TOOL-NEEDS-APPROVAL-P → :ask). An :ask is then answered by
the saved rules (LIST-PERMISSION-RULES of CONTEXT :permission-store or
AI-AGENT-PERMISSION-STORE) and CONTEXT :approved-permissions (this run's
\"always\" replies), appended last; they never turn a deny into an allow.
Then CONTEXT :permission-policy and *PERMISSION-POLICY* may tighten it.
DECISION is the policy-protocol decision behind EFFECT (for POLICY-EXPLAIN), or
NIL when the source's default or a policy function decided.")
  (:method ((agent ai-agent) source name arguments &key context)
    (let ((resources (tool-permission-resources source name arguments
                                                :context context)))
      (multiple-value-bind (effect rule decision)
          (%resources-effect agent source name arguments resources context)
        (values effect rule resources decision)))))

(defun %possible-deny (effect rule)
  "RULE when it is a deny behind an :ASK: it may concern the part of the call that
its tool cannot name (#118). Else NIL."
  (and (eq effect :ask)
       (permission-rule-p rule)
       (eq :deny (permission-rule-effect rule))
       rule))

(defun %resources-effect (agent source name arguments resources context)
  "→ (values EFFECT RULE DECISION) of AGENT's rule layers and policies for a call
of NAME touching RESOURCES (see AGENT-PERMISSION)."
  (let ((rules (append (ai-agent-permissions agent)
                       (coerce-permission-rules
                        (%context-get context :permissions)))))
    (multiple-value-bind (effect rule decision)
        (permission-rules-effect rules name resources)
      (unless effect
        (setf decision nil
              effect (if (tool-needs-approval-p source name arguments
                                                :context context)
                         :ask
                         :allow)))
      (when (eq effect :ask)
        (let ((approved (%approved-rules agent context)))
          (when approved
            (multiple-value-bind (answer answer-rule answer-decision)
                (permission-rules-effect (append rules approved) name resources)
              (when (member answer '(:allow :deny))
                (setf effect answer rule answer-rule decision answer-decision))))))
      (dolist (policy (list* (%context-get context :permission-policy)
                             *permission-policy*
                             (remove *permission-policy*
                                     (%context-get context :run-permission-policies))))
        (multiple-value-bind (tight tight-rule tight-decision)
            (permission-policy-effect policy name resources effect)
          (when (and tight
                     (or (> (%effect-rank tight) (%effect-rank effect))
                         ;; an ask that names a possible ban says more
                         (and (%possible-deny tight tight-rule)
                              (eq :ask effect)
                              (not (%possible-deny effect rule)))))
            (setf effect tight rule tight-rule decision tight-decision))))
      (values effect rule decision))))

(defun %denied-resources (agent source name arguments resources rule context)
  "The RESOURCES of a denied call that are denied on their own (#26): each
is re-checked alone. When none is (a policy denied the combination), the
ones the deciding RULE matches; failing that, all of them. \"*\" alone is denied
by any deny rule, so it is left out next to a named one (#118)."
  (if (and (typep agent 'ai-agent) (rest resources))
      (let ((denied (remove-if-not
                     (lambda (r)
                       (eq :deny (%resources-effect agent source name arguments
                                                    (list r) context)))
                     resources)))
        (or (remove "*" denied :test #'equal)
            denied
            (and (permission-rule-p rule)
                 (remove-if-not (lambda (r) (permission-rule-matches-p rule name r))
                                resources))
            resources))
      resources))

(defun %keep-permission-policy (run)
  "RUN is started, resumed or continued here: keep the *PERMISSION-POLICY* bound
here, if any, for the calls decided later."
  (when *permission-policy*
    (setf (%agent-run-bound-permission-policy run) *permission-policy*)))

(defun %run-permission-policies (run)
  "The policies RUN keeps: its own bound one, then the inherited ones."
  (when run
    (let ((bound (%agent-run-bound-permission-policy run))
          (inherited (%agent-run-inherited-permission-policies run)))
      (if bound (adjoin bound inherited) inherited))))

(defun %permission-context (run)
  (list :run run
        :permissions (%extra run :permissions)
        :permission-policy (%extra run :permission-policy)
        :run-permission-policies
        (%run-permission-policies run)
        :permission-store (%extra run :permission-store)
        :approved-permissions (agent-run-approved-permissions run)))

(defun %run-permission-store (run)
  (or (%extra run :permission-store)
      (ai-agent-permission-store (agent-run-agent run))))

(defun %rule-list (rule)
  "RULE as the (action resource effect) list COERCE-PERMISSION-RULE reads."
  (list (permission-rule-action rule) (permission-rule-resource rule)
        (permission-rule-effect rule)))

(defun %add-approved-permissions (run rules)
  (dolist (rule rules)
    (unless (find rule (agent-run-approved-permissions run) :test #'%same-rule-p)
      (setf (agent-run-approved-permissions run)
            (append (agent-run-approved-permissions run) (list rule))))))

(defun %always-rules (run inv)
  "The \"always\" reply's rules for INV: one :allow rule per
TOOL-PERMISSION-ALWAYS-RESOURCES."
  (let ((name (agent-invocation-name inv)))
    (mapcar (lambda (resource) (make-permission-rule name resource :allow))
            (remove-duplicates
             (tool-permission-always-resources
              (agent-invocation-source inv) name
              (agent-invocation-arguments inv)
              :context (%permission-context run))
             :test #'equal))))

(defun %remember-approval (run inv rules)
  "Add the \"always\" RULES of INV to RUN and save them in its store. INV is
already approved, so a store that signals cannot leave it :proposed (#29).
Around each save: SKIP-SAVE (keep the rule for this run only); around all of
them: APPROVE-ONCE (drop the rules: INV stays approved, once). → the rules
kept (NIL after APPROVE-ONCE)."
  (let ((added (remove-if (lambda (r)
                            (find r (agent-run-approved-permissions run)
                                  :test #'%same-rule-p))
                          rules))
        (store (%run-permission-store run)))
    (%add-approved-permissions run rules)
    (restart-case
        (progn
          (dolist (rule rules)
            (restart-case
                (handler-bind ((error (lambda (c)
                                        (signal 'agent-permission-save-error
                                                :run run :invocation inv
                                                :rule rule :cause c))))
                  (save-permission-rule store rule :agent (agent-run-agent run)))
              (skip-save ()
                :report "Keep the rule for this run only; do not save it"
                nil)))
          (%emit run :permission (list :invocation inv :rules rules))
          rules)
      (approve-once ()
        :report "Approve this call once; drop its \"always\" rules"
        (setf (agent-run-approved-permissions run)
              (remove-if (lambda (r) (member r added :test #'eq))
                         (agent-run-approved-permissions run)))
        nil))))

(defun %proposed-invocations (run)
  "RUN's invocations still waiting for an approval reply."
  (remove-if-not (lambda (i) (eq (agent-invocation-status i) :proposed))
                 (agent-run-invocations run)))

(defun agent-invocation-ask-reason (invocation)
  "Why INVOCATION asks, for the person who answers: the ban that may apply to the
part of the call its tool cannot name. NIL for an ordinary ask (#118)."
  (let ((rule (agent-invocation-possible-deny invocation)))
    (when rule
      (format nil "The rule that denies ~s may apply: the tool cannot tell everything this call touches~@[ (~a)~]"
              (permission-rule-resource rule)
              (permission-rule-feedback rule)))))

(defun %decide-permission (run inv source &optional phase)
  "→ (values EFFECT RULE RESOURCES): AGENT-PERMISSION for INV as RUN decides it
now. Records a copy of RESOURCES on INV (AGENT-INVOCATION-PERMISSION-RESOURCES).
The only writer of that record, so it is always the last decision's (#80).
PHASE (:INITIAL first check, :RECHECK approval reply or always-rule check) goes
to OBSERVE-AGENT-RUN with :PERMISSION-DECISION."
  (multiple-value-bind (effect rule resources decision)
      (agent-permission (agent-run-agent run) source (agent-invocation-name inv)
                        (agent-invocation-arguments inv)
                        :context (%permission-context run))
    (setf (slot-value inv 'permission-resources) (copy-list resources)
          (slot-value inv 'possible-deny) (%possible-deny effect rule))
    (observe-agent-run run :permission-decision
                       (list :invocation inv :effect effect :rule rule
                             :resources (copy-list resources) :phase phase
                             :decision decision))
    (values effect rule resources)))

(defun %now-allowed-p (run inv)
  "T when INV, asked before, is now allowed (an \"always\" rule matches)."
  (eq :allow (%decide-permission run inv (agent-invocation-source inv) :recheck)))

(defun %permission-denied-p (run inv source &optional phase)
  "T after recording INV as denied when the permission rules (or a policy)
deny it; the model gets a TOOL-PERMISSION-DENIED result. PHASE is passed to
%DECIDE-PERMISSION (:INITIAL for the first classification)."
  (multiple-value-bind (effect rule resources)
      (%decide-permission run inv source phase)
    (when (eq effect :deny)
      (%refuse-invocation run inv
                          (make-condition 'tool-permission-denied
                                          :action (agent-invocation-name inv)
                                          :resources (%denied-resources
                                                      (agent-run-agent run) source
                                                      (agent-invocation-name inv)
                                                      (agent-invocation-arguments inv)
                                                      resources rule
                                                      (%permission-context run))
                                          :call-resources resources
                                          :rule rule
                                          :feedback (and rule (permission-rule-feedback rule))))
      t)))

(defun %denied-on-approval-p (run inv)
  "T after recording INV as denied when the rules or a policy deny it now. An
approval reply runs this first: the arguments may have changed since the call
was asked (AG-UI editedArgs), and a deny always wins over an approval (#70)."
  (%permission-denied-p run inv (agent-invocation-source inv) :recheck))

(defun %emit-denial (run inv condition by)
  "The :PERMISSION event of a denial: (:invocation INV :condition CONDITION
:decision D :by BY), D being TOOL-PERMISSION-DENIED-DECISION (#35)."
  (when run
    (%emit run :permission
           (list :invocation inv :condition condition
                 :decision (tool-permission-denied-decision condition)
                 :by by))))

(defun %refuse-invocation (run inv condition &optional (by :policy))
  "Record INV as not run because of CONDITION (a TOOL-PERMISSION-DENIED): the
model gets TOOL-FAILURE-TEXT as an error result. BY is who decided
(DENIAL-DECISION); it goes on the :PERMISSION event."
  (setf (agent-invocation-status inv) :denied
        (agent-invocation-error-p inv) t
        (agent-invocation-result inv)
        (tool-failure-text condition (agent-invocation-name inv)))
  (%emit-denial run inv condition by)
  inv)

(defun %rejection (inv feedback &optional (by :user))
  (make-condition 'tool-permission-denied
                  :decision (denial-decision by)
                  :action (agent-invocation-name inv)
                  :feedback feedback))

(defun %reject-invocation (run inv feedback by &optional reason)
  "Deny INV after an approval reply (DENY-INVOCATION, the DENY / DENY-ALL
restarts). With FEEDBACK or BY other than :USER the model gets a
TOOL-PERMISSION-DENIED result; otherwise REASON (default \"denied\"). Every
path emits :PERMISSION."
  (let ((condition (%rejection inv feedback by)))
    (if (or feedback (not (eq by :user)))
        (%refuse-invocation run inv condition by)
        (progn
          (setf (agent-invocation-status inv) :denied
                (agent-invocation-result inv) (or reason "denied")
                (agent-invocation-error-p inv) nil)
          (%emit-denial run inv condition by)))
    inv))
