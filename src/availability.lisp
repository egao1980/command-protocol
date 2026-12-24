(in-package #:command-protocol)

;;;; Availability: the rule is the policy-protocol policy the command names,
;;;; asked through POLICY-PROTOCOL:EVALUATE-POLICY at each call.

(defgeneric context-facts (context)
  (:documentation "The facts of CONTEXT for the availability rule: a list of
(relation value...) as policy-protocol takes them in a request's context.")
  (:method ((context null))
    '()))

(defgeneric context-groups (context)
  (:documentation "The names of the groups in force in CONTEXT; NIL means every
command.")
  (:method ((context null))
    '()))

(defclass command-context ()
  ((facts :initarg :facts :initform '() :reader context-facts)
   (groups :initarg :groups :initform '() :reader context-groups))
  (:documentation "A plain context: the facts a policy sees and the groups in
force. Any object with methods on CONTEXT-FACTS and CONTEXT-GROUPS is a context
too; NIL is the context with no facts and every group."))

(defun make-command-context (&key facts groups)
  "A COMMAND-CONTEXT. FACTS is a list of policy-protocol context facts such as
(mode \"edit\"); GROUPS the names of the groups in force (NIL: every command)."
  (make-instance 'command-context :facts facts :groups groups))

(defparameter *destructive-default-reason*
  "This command is destructive and no rule permits it: it needs approval."
  "The reason given when no rule decides about a :DESTRUCTIVE command.")

(defun designated-invocation (invocation-or-name)
  "The command and the argument plist INVOCATION-OR-NAME stands for."
  (if (consp invocation-or-name)
      (values (find-command (first invocation-or-name)) (rest invocation-or-name))
      (values (find-command invocation-or-name) '())))

(defun argument-fact-value (value)
  "VALUE as it appears in an argument fact; second value false when a value of
this kind is no fact."
  (typecase value
    (keyword (values (string-downcase (symbol-name value)) t))
    ((or string real) (values value t))
    (t (values nil nil))))

(defun availability-request (command arguments context)
  "The policy-protocol request for COMMAND: the action is the external name, the
resources are policy-protocol's default, the context is CONTEXT's facts plus
the effect, the groups and the supplied arguments."
  (policy-protocol:make-policy-request
   :action (command-external-name command)
   :context (append
             (context-facts context)
             (list (list "effect" (string-downcase (symbol-name (command-effect command)))))
             (loop for group in (command-groups command)
                   collect (list "group" (string-downcase (symbol-name group))))
             (loop for argument in (command-arguments command)
                   for tail = (loop for tail on arguments by #'cddr
                                    when (and (rest tail)
                                              (eq argument (find-argument command (first tail))))
                                      return tail)
                   when tail
                     append (multiple-value-bind (value fact-p)
                                (argument-fact-value (second tail))
                              (when fact-p
                                (list (list "argument"
                                            (string-downcase
                                             (symbol-name (argument-name argument)))
                                            value))))))))

(defun command-availability (invocation-or-name context)
  "Whether a command may run in CONTEXT. Returns three values: the effect
(:PERMIT, :ASK or :FORBID), the reason (the deciding rule's feedback string or
NIL) and the policy-protocol decision (NIL when the command names no policy).

INVOCATION-OR-NAME is an invocation (its supplied arguments become facts) or a
command designator. The rule is the policy of the command's :ENABLED-WHEN,
looked up by name at each call. When the command names no policy or no rule
decides, the effect is :ASK for a :DESTRUCTIVE command (with a fixed reason)
and :PERMIT otherwise. Signals UNKNOWN-COMMAND; conditions of policy-protocol
pass through."
  (multiple-value-bind (command arguments) (designated-invocation invocation-or-name)
    (let* ((policy-name (second (command-enabled-when command)))
           (decision (and policy-name
                          (policy-protocol:evaluate-policy
                           policy-name
                           (availability-request command arguments context))))
           (effect (if decision
                       (policy-protocol:decision-effect decision)
                       :no-decision)))
      (cond ((not (eq effect :no-decision))
             (values effect (policy-protocol:decision-feedback decision) decision))
            ((eq (command-effect command) :destructive)
             (values :ask *destructive-default-reason* decision))
            (t
             (values :permit nil decision))))))

(defun explain-availability (invocation-or-name context &optional stream)
  "Why a command is or is not available in CONTEXT, as text: what
POLICY-PROTOCOL:POLICY-EXPLAIN gives for the decision of COMMAND-AVAILABILITY.
Returns the text and also writes it to STREAM when one is given."
  (multiple-value-bind (effect reason decision)
      (command-availability invocation-or-name context)
    (let ((text (if decision
                    (policy-protocol:policy-explain decision nil)
                    (format nil "Decision: ~(~A~).~%The command names no policy.~@[~%~A~]~%"
                            effect reason))))
      (when stream
        (write-string text stream))
      text)))

(defun available-commands (context &key groups effect)
  "The commands of the groups in force (GROUPS, else (CONTEXT-GROUPS CONTEXT),
else every command), in GROUP-COMMANDS order group by group, each once, without
those whose availability in CONTEXT is :FORBID. EFFECT keeps one effect class."
  (let* ((in-force (or groups (context-groups context)))
         (candidates (if in-force
                         (let ((commands '()))
                           (dolist (group in-force (nreverse commands))
                             (dolist (command (commands-of-group-named
                                               (if (typep group 'command-group)
                                                   (group-name group)
                                                   group)))
                               (pushnew command commands))))
                         (all-commands))))
    (remove-if-not (lambda (command)
                     (and (or (null effect) (eq effect (command-effect command)))
                          (not (eq :forbid (command-availability command context)))))
                   candidates)))

;;; COMMAND-DEPENDENCIES. policy-protocol 0.6.1 exports the rules and their
;;; conditions as forms but nothing that lists the relations a condition
;;; reads, so the condition is walked here by policy-protocol's condition
;;; grammar: connectives over comparisons and atoms (relation argument...).

(defparameter *condition-connectives* '("AND" "OR" "NOT"))

(defparameter *condition-comparisons* '("=" "/=" "<" "<=" ">" ">="))

(defun condition-relations (form)
  "The relation names (lower-case strings) the policy condition FORM reads."
  (if (and (consp form) (typep (first form) '(or symbol string)))
      (let ((head (string (first form))))
        (cond ((member head *condition-connectives* :test #'string-equal)
               (loop for part in (rest form) append (condition-relations part)))
              ((member head *condition-comparisons* :test #'string=)
               (loop for part in (rest form)
                     when (consp part)
                       append (condition-relations part)))
              (t (list (string-downcase head)))))
      '()))

(defun policy-rules-of (policy)
  "The rules of POLICY, through its layers when it is layered."
  (typecase policy
    (null '())
    (symbol (policy-rules-of (policy-protocol:find-policy policy)))
    (policy-protocol:layered-policy
     (loop for layer in (policy-protocol:layered-policy-layers policy)
           append (policy-rules-of layer)))
    (t (policy-protocol:policy-rules policy))))

(defun command-dependencies (command)
  "The names (lower-case strings, sorted, each once) of the relations the
policy of COMMAND's :ENABLED-WHEN reads in its rule conditions; NIL when the
command names no policy or the policy is not defined. A consumer that keeps an
availability answer asks again only when a fact of one of these relations
changes."
  (let* ((command (find-command command))
         (policy-name (second (command-enabled-when command))))
    (sort (remove-duplicates
           (loop for rule in (and policy-name (policy-rules-of policy-name))
                 append (condition-relations (policy-protocol:policy-rule-condition rule)))
           :test #'string=)
          #'string<)))
