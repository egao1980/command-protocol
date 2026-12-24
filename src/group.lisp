(in-package #:command-protocol)

;;;; Command groups. A command names its groups; a group does not list
;;;; commands. A group may include other groups.

(defclass command-group ()
  ((name :initarg :name :reader group-name)
   (label :initarg :label :reader group-label)
   (order :initarg :order :initform 0 :reader group-order)
   (includes :initarg :includes :initform '() :reader group-includes)
   (description :initarg :documentation :initform nil :reader group-documentation))
  (:documentation "A named group of commands. Readers: GROUP-NAME (the symbol),
GROUP-LABEL, GROUP-ORDER (a real, default 0), GROUP-INCLUDES (the names of the
groups it includes) and GROUP-DOCUMENTATION."))

(defmethod print-object ((group command-group) stream)
  (print-unreadable-object (group stream :type t)
    (format stream "~S" (group-name group))))

(defvar *command-groups* '()
  "The command groups in definition order.")

(defun all-command-groups ()
  "The defined command groups in definition order (a fresh list)."
  (copy-list *command-groups*))

(defun find-command-group (name &key (errorp t))
  "The command group NAME (a symbol, or a group, returned as is). When there is
none, signals UNKNOWN-COMMAND-GROUP or, with ERRORP false, returns NIL."
  (cond ((typep name 'command-group) name)
        ((find name *command-groups* :key #'group-name))
        (errorp (error 'unknown-command-group :name name))
        (t nil)))

(defun includes-lead-back-p (name includes)
  "True when INCLUDES, followed through the defined groups, reach NAME."
  (let ((seen '()))
    (labels ((reaches-p (group-name)
               (cond ((eq group-name name) t)
                     ((member group-name seen) nil)
                     (t
                      (push group-name seen)
                      (let ((group (find-command-group group-name :errorp nil)))
                        (and group (some #'reaches-p (group-includes group))))))))
      (some #'reaches-p includes))))

(defun ensure-command-group (name &key includes label (order 0) documentation)
  "Define the command group NAME (a symbol) and return the COMMAND-GROUP; the
functional form of DEFINE-COMMAND-GROUP. A group of that name is replaced in
place. INCLUDES names the groups it includes (defined or not), LABEL defaults
to the name with hyphens as spaces and a capital first letter, ORDER (a real,
default 0) sorts it among the groups another group includes.

Includes that lead back to NAME signal COMMAND-GROUP-CYCLE; any other refused
definition signals INVALID-COMMAND-DECLARATION. Both leave the registry as it
was."
  (unless (and name (symbolp name))
    (refuse-declaration name "A command group name is a symbol."))
  (unless (and (listp includes) (null (cdr (last includes))) (every #'symbolp includes))
    (refuse-declaration name "The includes ~S are not a list of group names." includes))
  (unless (typep label '(or null string))
    (refuse-declaration name "The label ~S is not a string." label))
  (unless (realp order)
    (refuse-declaration name "The order ~S is not a real number." order))
  (unless (typep documentation '(or null string))
    (refuse-declaration name "The documentation ~S is not a string." documentation))
  (when (includes-lead-back-p name includes)
    (error 'command-group-cycle :name name))
  (let ((group (make-instance 'command-group
                              :name name
                              :label (or label (default-label (default-external-name name)))
                              :order order
                              :includes (copy-list includes)
                              :documentation documentation))
        (old (find-command-group name :errorp nil)))
    (if old
        (setf (first (member old *command-groups*)) group)
        (setf *command-groups* (append *command-groups* (list group))))
    (incf *registry-generation*)
    group))

(defun remove-command-group (name)
  "Remove the command group NAME from the registry. Returns true when there was
one. Commands that name the group keep naming it."
  (let ((group (find-command-group name :errorp nil)))
    (when group
      (setf *command-groups* (remove group *command-groups*)))
    (incf *registry-generation*)
    (and group t)))

(defparameter *define-command-group-options*
  '((:label :label :value)
    (:order :order :value)
    (:documentation :documentation :value)))

(defmacro define-command-group (name (&rest included-groups) &body options)
  "Define the command group NAME; evaluates to the COMMAND-GROUP.

  (define-command-group edit (clipboard) (:label \"Edit\") (:order 20))

INCLUDED-GROUPS sit where DEFCLASS has superclasses. OPTIONS: (:label string),
(:order real), (:documentation string). Expands to ENSURE-COMMAND-GROUP."
  (multiple-value-bind (keyword-arguments problem)
      (translate-options options *define-command-group-options*)
    (if problem
        `(error 'invalid-command-declaration :name ',name :reason ,problem)
        `(ensure-command-group ',name :includes ',included-groups ,@keyword-arguments))))

(defun included-groups (group)
  "The defined groups GROUP includes, by :ORDER and then definition order."
  (stable-sort (remove-if-not (lambda (candidate)
                                (member (group-name candidate) (group-includes group)))
                              *command-groups*)
               #'< :key #'group-order))

(defun commands-of-group-named (name)
  "The commands of the group NAME, defined or not: those that name it, in
declaration order, then those of the defined groups it includes, by :ORDER and
then definition order, depth first, each command once."
  (let ((visited '())
        (commands '()))
    (labels ((visit (name)
               (unless (member name visited)
                 (push name visited)
                 (dolist (command *commands*)
                   (when (member name (command-groups command))
                     (pushnew command commands)))
                 (let ((group (find-command-group name :errorp nil)))
                   (when group
                     (dolist (included (included-groups group))
                       (visit (group-name included))))))))
      (visit name))
    (nreverse commands)))

(defun group-commands (group-or-name)
  "The commands of a group (a COMMAND-GROUP or its name): its own commands in
declaration order, then those of the groups it includes, by :ORDER and then
definition order, depth first, each command once. An included group that is
not defined is skipped. An undefined GROUP-OR-NAME signals
UNKNOWN-COMMAND-GROUP."
  (commands-of-group-named (group-name (find-command-group group-or-name))))
