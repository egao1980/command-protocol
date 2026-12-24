(in-package #:command-protocol)

;;;; Declared commands: the classes, the arguments schema, the registry,
;;;; ENSURE-COMMAND and DEFINE-COMMAND.

;;; Classes

(defclass command-argument ()
  ((name :initarg :name :reader argument-name
         :documentation "The argument's keyword.")
   (schema :initarg :schema :reader argument-schema
           :documentation "The type and slot options as declared, a list.")
   (description :initarg :description :initform nil :reader argument-documentation
                :documentation "The :DESCRIPTION slot option, or NIL.")
   (default :initarg :default :initform nil :reader argument-default
            :documentation "The :DEFAULT slot option, or NIL.")
   (default-p :initarg :default-p :initform nil :reader argument-default-p)
   (optional-p :initarg :optional-p :initform nil :reader argument-optional-p
               :documentation "True with :OPTIONAL T or a :DEFAULT.")
   (slot :initarg :slot :reader argument-slot
         :documentation "The uninterned slot name in the schema classes.")
   (schema-class :initarg :schema-class :reader argument-schema-class
                 :documentation "The one-slot schema-protocol schema of this argument."))
  (:documentation "One argument of a command. Readers: ARGUMENT-NAME (the
keyword), ARGUMENT-SCHEMA (the type and slot options as declared),
ARGUMENT-DOCUMENTATION (its :DESCRIPTION), ARGUMENT-DEFAULT and
ARGUMENT-OPTIONAL-P (true with :OPTIONAL T or a :DEFAULT)."))

(defmethod print-object ((argument command-argument) stream)
  (print-unreadable-object (argument stream :type t)
    (format stream "~S ~S" (argument-name argument) (first (argument-schema argument)))))

(defclass command ()
  ((name :initarg :name :reader command-name)
   (external-name :initarg :external-name :reader command-external-name)
   (arguments :initarg :arguments :reader command-arguments)
   (arguments-schema :initarg :arguments-schema :reader command-arguments-schema)
   (description :initarg :documentation :initform nil :reader command-documentation)
   (label :initarg :label :reader command-label)
   (groups :initarg :groups :initform '() :reader command-groups)
   (effect :initarg :effect :reader command-effect)
   (shortcut :initarg :shortcut :initform nil :reader command-shortcut)
   (enabled-when :initarg :enabled-when :initform nil :reader command-enabled-when)
   (returns :initarg :returns :initform nil :reader command-returns)
   (function :initarg :function :initform nil :reader command-function)
   (offline :initarg :offline :reader command-offline))
  (:documentation "A declared command: an operation the program offers, with a
name, typed arguments, groups and a rule for when it is available. Made by
ENSURE-COMMAND or DEFINE-COMMAND. Readers: COMMAND-NAME (the symbol),
COMMAND-EXTERNAL-NAME, COMMAND-ARGUMENTS (COMMAND-ARGUMENT objects in order),
COMMAND-ARGUMENTS-SCHEMA (one schema-protocol schema), COMMAND-DOCUMENTATION,
COMMAND-LABEL, COMMAND-GROUPS, COMMAND-EFFECT, COMMAND-SHORTCUT,
COMMAND-ENABLED-WHEN, COMMAND-RETURNS, COMMAND-FUNCTION, COMMAND-OFFLINE."))

(defmethod print-object ((command command) stream)
  (print-unreadable-object (command stream :type t)
    (format stream "~S" (command-name command))))

;;; Defaults

(defun default-external-name (name)
  "The symbol's name in lower case."
  (string-downcase (symbol-name name)))

(defun default-label (external-name)
  "EXTERNAL-NAME with hyphens as spaces and the first letter in upper case."
  (let ((label (substitute #\Space #\- (copy-seq external-name))))
    (when (plusp (length label))
      (setf (char label 0) (char-upcase (char label 0))))
    label))

;;; The arguments schema.
;;;
;;; Each argument owns a one-slot schema-protocol schema class; the command's
;;; schema inherits from them, so every slot is declared once. The classes are
;;; anonymous and their slot names uninterned: nothing is interned or defined
;;; in the caller's package, and the classes go away with the command.

(defparameter *reserved-slot-options*
  '(:name :initarg :initargs :initform :initfunction :accessor :reader :writer
    :readers :writers :allocation)
  "Slot options an argument declaration may not use: the declaration owns the
slot's name and initarg, and it defines no function.")

(defun refuse-declaration (name control &rest arguments)
  (error 'invalid-command-declaration
         :name name
         :reason (apply #'format nil control arguments)))

(defun make-schema-class (direct-superclasses direct-slots)
  (make-instance 'schema-protocol:schema-class
                 :direct-superclasses direct-superclasses
                 :direct-slots direct-slots))

(defun argument-slot-specification (slot key type options)
  "The canonical slot specification of an argument: the one translation of a
declaration into schema-protocol's slot options. :DEFAULT becomes the initform
of an optional slot, as in DEFSCHEMA; every other option is passed as given."
  (let ((default-p (not (eq (getf options :default options) options))))
    (append (list :name slot :type type :initargs (list key))
            (when default-p
              (let ((default (getf options :default)))
                (list :initform `',default
                      :initfunction (constantly default)
                      :optional t)))
            (loop for (option value) on options by #'cddr
                  unless (or (eq option :default)
                             (and default-p (eq option :optional)))
                    collect option and collect value))))

(defun parse-argument (command-name declaration)
  "A COMMAND-ARGUMENT from DECLARATION: (name type &rest slot-options) or a
bare name for type T."
  (multiple-value-bind (name type options)
      (cond ((and (symbolp declaration) declaration)
             (values declaration t '()))
            ((and (consp declaration)
                  (symbolp (first declaration))
                  (first declaration)
                  (consp (rest declaration))
                  (listp (cddr declaration)))
             (values (first declaration) (second declaration) (cddr declaration)))
            (t
             (refuse-declaration command-name
                                 "~S is not an argument declaration: (name type option...) or a name."
                                 declaration)))
    (unless (and (evenp (length options))
                 (loop for option in options by #'cddr always (keywordp option)))
      (refuse-declaration command-name
                          "The slot options of the argument ~S are not a list of keywords and values."
                          name))
    (loop for option in options by #'cddr
          when (member option *reserved-slot-options*)
            do (refuse-declaration command-name
                                   "The argument ~S may not use the slot option ~S."
                                   name option))
    (let* ((key (intern (symbol-name name) :keyword))
           (slot (make-symbol (symbol-name name)))
           (default-p (not (eq (getf options :default options) options)))
           (schema-class
             (handler-case
                 (make-schema-class (list (find-class 'schema-protocol:schema-object))
                                    (list (argument-slot-specification slot key type options)))
               (error (condition)
                 (refuse-declaration command-name
                                     "schema-protocol refuses the argument ~S: ~A"
                                     name condition)))))
      (make-instance 'command-argument
                     :name key
                     :schema (cons type (copy-list options))
                     :description (getf options :description)
                     :default (getf options :default)
                     :default-p default-p
                     :optional-p (and (or default-p (getf options :optional)) t)
                     :slot slot
                     :schema-class schema-class))))

(defun make-arguments-schema (arguments)
  "The schema-protocol schema of ARGUMENTS: a class that inherits one slot from
each argument's own schema, in declaration order."
  (make-schema-class (or (reverse (mapcar #'argument-schema-class arguments))
                         (list (find-class 'schema-protocol:schema-object)))
                     '()))

(defun find-argument (command name)
  "The argument of COMMAND that NAME (a keyword, a symbol or a string) names,
compared by name, or NIL."
  (and (typep name '(or symbol string))
       (find (string name) (command-arguments command)
             :key #'argument-name :test #'string=)))

;;; The registry: one per image, keyed by the command's symbol.

(defvar *commands* '()
  "The commands in declaration order.")

(defvar *commands-by-name* (make-hash-table :test 'eq)
  "Command symbol -> command.")

(defvar *commands-by-external-name* (make-hash-table :test 'equalp)
  "External name (case ignored) -> command.")

(defvar *registry-generation* 0)

(defun registry-generation ()
  "An integer that grows on every ENSURE-COMMAND, REMOVE-COMMAND,
ENSURE-COMMAND-GROUP and REMOVE-COMMAND-GROUP. Consumers compare it to know
that the declarations changed."
  *registry-generation*)

(defun all-commands ()
  "The declared commands in declaration order (a fresh list)."
  (copy-list *commands*))

(defun read-replacement (prompt)
  "For the :INTERACTIVE option of USE-VALUE restarts: one evaluated value."
  (format *query-io* "~&~A: " prompt)
  (force-output *query-io*)
  (list (eval (read *query-io*))))

(defun find-command (designator &key (errorp t))
  "The command DESIGNATOR names: its symbol, its external-name string (case
ignored) or a command (returned as is). When there is none, signals
UNKNOWN-COMMAND (restart USE-VALUE: another designator, looked up again) or,
with ERRORP false, returns NIL."
  (let ((command (typecase designator
                   (command designator)
                   (string (gethash designator *commands-by-external-name*))
                   (symbol (gethash designator *commands-by-name*)))))
    (cond (command)
          (errorp
           (restart-case (error 'unknown-command :name designator)
             (use-value (value)
               :report "Use another command name or a command."
               :interactive (lambda () (read-replacement "Command or name (evaluated)"))
               (find-command value))))
          (t nil))))

(defun register-command (command)
  (let* ((name (command-name command))
         (old (gethash name *commands-by-name*)))
    (cond (old
           (remhash (command-external-name old) *commands-by-external-name*)
           (setf (first (member old *commands*)) command))
          (t
           (setf *commands* (append *commands* (list command)))))
    (setf (gethash name *commands-by-name*) command
          (gethash (command-external-name command) *commands-by-external-name*) command)
    (incf *registry-generation*)
    command))

(defun remove-command (name)
  "Remove the command NAME (a designator as for FIND-COMMAND) from the
registry. Returns true when there was one."
  (let ((command (find-command name :errorp nil)))
    (when (and command (eq command (gethash (command-name command) *commands-by-name*)))
      (remhash (command-name command) *commands-by-name*)
      (remhash (command-external-name command) *commands-by-external-name*)
      (setf *commands* (remove command *commands*)))
    (incf *registry-generation*)
    (and command t)))

;;; ENSURE-COMMAND

(defparameter *command-keywords*
  '(:arguments :documentation :label :external-name :groups :effect :shortcut
    :enabled-when :returns :function :offline))

(defun policy-rule-form-p (form)
  "True for (policy name): the tag compared by name, NAME a symbol."
  (and (consp form)
       (symbolp (first form))
       (string= "POLICY" (first form))
       (consp (rest form))
       (null (cddr form))
       (symbolp (second form))
       (second form)
       t))

(defun ensure-command (name &rest options
                       &key arguments documentation label external-name groups
                         (effect :write) shortcut enabled-when returns function
                         offline
                       &allow-other-keys)
  "Declare the command NAME (a symbol) and return the COMMAND object; the
functional form of DEFINE-COMMAND. A command of that name is replaced in place.

ARGUMENTS is a list of (name type &rest slot-options) in schema-protocol's slot
syntax, or bare names for type T. EXTERNAL-NAME defaults to the symbol's name in
lower case, LABEL to that name with hyphens as spaces and a capital first
letter. GROUPS is a list of group names. EFFECT is :READ, :WRITE (the default)
or :DESTRUCTIVE. ENABLED-WHEN is (policy name), a policy-protocol policy looked
up when availability is asked. RETURNS is stored. FUNCTION is what RUN-COMMAND
calls. OFFLINE is :QUEUE, :DROP or :BLOCK (default: :BLOCK for a destructive
command, :QUEUE otherwise).

A refused declaration signals INVALID-COMMAND-DECLARATION and leaves the
registry as it was."
  (flet ((refuse (control &rest format-arguments)
           (apply #'refuse-declaration name control format-arguments))
         (string-or-null-p (value)
           (typep value '(or null string))))
    (unless (and name (symbolp name))
      (refuse "A command name is a symbol."))
    (loop for key in options by #'cddr
          unless (member key *command-keywords*)
            do (refuse "~S is not a command option." key))
    (unless (and (listp arguments) (null (cdr (last arguments))))
      (refuse "The arguments are a list."))
    (unless (string-or-null-p documentation)
      (refuse "The documentation ~S is not a string." documentation))
    (unless (string-or-null-p label)
      (refuse "The label ~S is not a string." label))
    (unless (string-or-null-p external-name)
      (refuse "The external name ~S is not a string." external-name))
    (unless (string-or-null-p shortcut)
      (refuse "The shortcut ~S is not a string." shortcut))
    (unless (and (listp groups) (every #'symbolp groups))
      (refuse "The groups ~S are not a list of group names." groups))
    (unless (member effect '(:read :write :destructive))
      (refuse "The effect ~S is not :READ, :WRITE or :DESTRUCTIVE." effect))
    (unless (member offline '(nil :queue :drop :block))
      (refuse "The offline rule ~S is not :QUEUE, :DROP or :BLOCK." offline))
    (unless (or (null enabled-when) (policy-rule-form-p enabled-when))
      (refuse "The rule ~S is not (policy name)." enabled-when))
    (unless (typep function '(or null symbol function))
      (refuse "~S is not a function designator." function))
    (let* ((external-name (or external-name (default-external-name name)))
           (holder (gethash external-name *commands-by-external-name*))
           (parsed (mapcar (lambda (declaration) (parse-argument name declaration))
                           arguments)))
      (when (and holder (not (eq name (command-name holder))))
        (refuse "The external name ~S belongs to the command ~S."
                external-name (command-name holder)))
      (loop for (argument . others) on parsed
            when (find (argument-name argument) others :key #'argument-name)
              do (refuse "The argument ~S is declared twice." (argument-name argument)))
      (let ((schema (handler-case (make-arguments-schema parsed)
                      (error (condition)
                        (refuse "schema-protocol refuses the arguments: ~A" condition)))))
        ;; Every check has passed: only now does the registry change.
        (register-command
         (make-instance 'command
                        :name name
                        :external-name external-name
                        :arguments parsed
                        :arguments-schema schema
                        :documentation documentation
                        :label (or label (default-label external-name))
                        :groups (copy-list groups)
                        :effect effect
                        :shortcut shortcut
                        :enabled-when (copy-list enabled-when)
                        :returns returns
                        :function function
                        :offline (or offline
                                     (if (eq effect :destructive) :block :queue))))))))

;;; DEFINE-COMMAND

(defun translate-options (options table)
  "The keyword arguments (a list of forms) for the options of a defining macro.
TABLE maps an option keyword to (function-keyword kind), KIND one of :VALUE
(one datum, quoted), :LIST (the data, quoted) or :FUNCTION (a symbol is quoted,
another form is evaluated). Second value: a string saying what is wrong, when
something is."
  (let ((seen '())
        (forms '()))
    (dolist (option options (values (nreverse forms) nil))
      (unless (and (consp option) (null (cdr (last option))))
        (return (values nil (format nil "~S is not an option: (keyword value...)." option))))
      (destructuring-bind (key &rest values) option
        (let ((entry (and (symbolp key) (assoc key table))))
          (cond ((null entry)
                 (return (values nil (format nil "~S is not an option." key))))
                ((member key seen)
                 (return (values nil (format nil "The option ~S is given twice." key))))
                ((and (not (eq (third entry) :list))
                      (not (and values (null (rest values)))))
                 (return (values nil (format nil "The option ~S takes one value." key)))))
          (push key seen)
          (push (second entry) forms)
          (push (ecase (third entry)
                  (:value `',(first values))
                  (:list `',values)
                  (:function (if (symbolp (first values))
                                 `',(first values)
                                 (first values))))
                forms))))))

(defparameter *define-command-options*
  '((:documentation :documentation :value)
    (:label :label :value)
    (:name :external-name :value)
    (:groups :groups :list)
    (:effect :effect :value)
    (:shortcut :shortcut :value)
    (:enabled-when :enabled-when :value)
    (:returns :returns :value)
    (:function :function :function)
    (:offline :offline :value)))

(defmacro define-command (name (&rest arguments) &body options)
  "Declare the command NAME; evaluates to the COMMAND object.

  (define-command rename-item
      ((item integer :description \"The item to rename\")
       (name string :min-length 1))
    (:documentation \"Rename an item\")
    (:groups edit)
    (:effect :write)
    (:enabled-when (policy can-edit))
    (:function rename-item!))

ARGUMENTS are in order, each (name type &rest slot-options) in schema-protocol's
slot syntax or a bare name for type T. OPTIONS: (:documentation string),
(:label string), (:name string) for the external name, (:groups group...),
(:effect :read | :write | :destructive), (:shortcut string),
(:enabled-when (policy policy-name)), (:returns type), (:function designator),
(:offline :queue | :drop | :block). Nothing is evaluated except a :FUNCTION
form that is not a symbol. Expands to ENSURE-COMMAND; a refused declaration
signals INVALID-COMMAND-DECLARATION when the form is evaluated. No function or
accessor is defined."
  (multiple-value-bind (keyword-arguments problem)
      (translate-options options *define-command-options*)
    (if problem
        `(error 'invalid-command-declaration :name ',name :reason ,problem)
        `(ensure-command ',name :arguments ',arguments ,@keyword-arguments))))
