(in-package #:command-protocol)

;;;; Invocations: the list (name . plist). Validation and coercion are
;;;; schema-protocol's, one argument at a time through the argument's own
;;;; schema, so a pending invocation validates like a complete one.

(defun make-invocation (name &rest plist)
  "The invocation (name . PLIST) of the command NAME (a designator as for
FIND-COMMAND; the command must exist). The values are not validated."
  (cons (command-name (find-command name)) (copy-list plist)))

(defun invocation-name (invocation)
  "The command name at the head of INVOCATION."
  (first invocation))

(defun invocation-command (invocation)
  "The COMMAND object INVOCATION names. Signals UNKNOWN-COMMAND."
  (find-command (first invocation)))

(defun invocation-arguments (invocation)
  "The plist of the arguments INVOCATION supplies."
  (rest invocation))

(defun supplied-arguments (command plist)
  "An alist (argument . value) of the arguments PLIST supplies, in declaration
order. Keys are compared by name; the first of a repeated key counts. A key
that is no argument of COMMAND signals UNKNOWN-ARGUMENT (restart SKIP-ARGUMENT).
A last key with no value supplies nothing."
  (let ((pairs '()))
    (loop for tail on plist by #'cddr
          for key = (first tail)
          for argument = (find-argument command key)
          do (cond ((null argument)
                    (restart-case (error 'unknown-argument :command command :name key)
                      (skip-argument ()
                        :report "Go on without that key."
                        nil)))
                   ((null (rest tail)))
                   ((assoc argument pairs))
                   (t (push (cons argument (second tail)) pairs))))
    (loop for argument in (command-arguments command)
          for pair = (assoc argument pairs)
          when pair
            collect pair)))

(defun present-arguments (command plist)
  "The arguments of COMMAND that PLIST has a key for. Signals nothing."
  (loop for tail on plist by #'cddr
        for argument = (find-argument command (first tail))
        when (and argument (rest tail))
          collect argument))

(defparameter *value-check-options*
  '(:min-length :max-length :minimum :maximum :pattern :format)
  "The slot options SCHEMA-PROTOCOL:VALIDATE-VALUE takes; the others of an
argument declaration (:optional, :default, :description...) check nothing.")

(defun validate-argument-value (argument value coerce)
  "VALUE as schema-protocol returns it for ARGUMENT's schema; second value the
schema-protocol issue when it does not fit, else NIL."
  (destructuring-bind (type &rest options) (argument-schema argument)
    (handler-case
        (values (apply #'schema-protocol:validate-value type value
                       :coerce coerce
                       (loop for (option option-value) on options by #'cddr
                             when (member option *value-check-options*)
                               collect option and collect option-value))
                nil)
      (schema-protocol:schema-validation-error (condition)
        (values nil
                (or (first (schema-protocol:schema-validation-error-issues condition))
                    (error condition)))))))

(defun check-argument (command argument value coerce)
  "The validated VALUE of ARGUMENT and T. A value that does not fit signals
INVALID-ARGUMENT with the restarts USE-VALUE (another value, checked again) and
DROP-ARGUMENT (the values NIL and NIL: the argument stays pending)."
  (loop
    (multiple-value-bind (checked issue) (validate-argument-value argument value coerce)
      (when (null issue)
        (return (values checked t)))
      (restart-case (error 'invalid-argument :command command :argument argument
                                             :value value :cause issue)
        (use-value (new-value)
          :report "Use another value (it is checked again)."
          :interactive (lambda () (read-replacement "Value (evaluated)"))
          (setf value new-value))
        (drop-argument ()
          :report "Leave the argument pending."
          (return (values nil nil)))))))

(defun validate-invocation (invocation &key coerce)
  "The normalized INVOCATION: the command's symbol, then the supplied arguments
in declaration order, each value as schema-protocol returns it. Defaults are
not added and missing arguments are not an error. COERCE true asks for
schema-protocol's coercion (\"42\" -> 42). The input is not changed.

Signals UNKNOWN-COMMAND (restart USE-VALUE), UNKNOWN-ARGUMENT for a key that is
no argument (restart SKIP-ARGUMENT) and INVALID-ARGUMENT for a value that does
not fit, once per offending argument in declaration order (restarts USE-VALUE
and DROP-ARGUMENT)."
  (let* ((command (find-command (first invocation)))
         (supplied (supplied-arguments command (rest invocation))))
    (cons (command-name command)
          (loop for (argument . value) in supplied
                append (multiple-value-bind (checked keep)
                           (check-argument command argument value coerce)
                         (when keep
                           (list (argument-name argument) checked)))))))

(defun missing-arguments (invocation)
  "The argument objects INVOCATION does not supply yet, in declaration order,
without the optional ones."
  (let* ((command (find-command (first invocation)))
         (present (present-arguments command (rest invocation))))
    (remove-if (lambda (argument)
                 (or (argument-optional-p argument) (member argument present)))
               (command-arguments command))))

(defun next-argument (invocation)
  "The first of (MISSING-ARGUMENTS INVOCATION), or NIL."
  (first (missing-arguments invocation)))

(defun complete-p (invocation)
  "True when INVOCATION supplies every argument that is not optional."
  (null (missing-arguments invocation)))

(defun supply-argument (invocation name value &key coerce)
  "A new invocation with the argument NAME (a keyword or a symbol) set to VALUE,
validated as by VALIDATE-INVOCATION; an argument already supplied is replaced.
INVOCATION is not changed and its other values are not checked again.

Signals UNKNOWN-COMMAND, UNKNOWN-ARGUMENT (SKIP-ARGUMENT: a copy with nothing
set) and INVALID-ARGUMENT (USE-VALUE; DROP-ARGUMENT: the argument is left
pending)."
  (let* ((command (find-command (first invocation)))
         (argument (find-argument command name))
         (others (and argument
                      (loop for tail on (rest invocation) by #'cddr
                            unless (or (null (rest tail))
                                       (eq argument (find-argument command (first tail))))
                              append (list (first tail) (second tail))))))
    (if (null argument)
        (restart-case (error 'unknown-argument :command command :name name)
          (skip-argument ()
            :report "Go on without that key."
            (cons (command-name command) (copy-list (rest invocation)))))
        (multiple-value-bind (checked keep) (check-argument command argument value coerce)
          (cons (command-name command)
                (if keep
                    (append others (list (argument-name argument) checked))
                    others))))))

(defun fits-argument-p (command name value &key coerce)
  "True when VALUE passes the schema of the argument NAME of COMMAND (a
designator as for FIND-COMMAND); with COERCE true, when it can be coerced to
pass. The hook for pickers. Signals UNKNOWN-COMMAND and UNKNOWN-ARGUMENT."
  (let* ((command (find-command command))
         (argument (or (find-argument command name)
                       (error 'unknown-argument :command command :name name))))
    (null (nth-value 1 (validate-argument-value argument value coerce)))))
