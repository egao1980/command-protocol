(in-package #:command-protocol)

;;;; Conditions and restart functions (the table of the K0 contract).

(define-condition command-error (error)
  ()
  (:documentation "The root of every condition command-protocol signals."))

(define-condition invalid-command-declaration (command-error)
  ((name :initarg :name :reader command-error-name)
   (reason :initarg :reason :reader command-error-reason))
  (:documentation "A command or group declaration was refused. The registry is
as it was. COMMAND-ERROR-NAME is the name being declared, COMMAND-ERROR-REASON
a string.")
  (:report (lambda (condition stream)
             (format stream "Invalid declaration of ~S: ~A"
                     (command-error-name condition)
                     (command-error-reason condition)))))

(define-condition unknown-command (command-error)
  ((name :initarg :name :reader command-error-name))
  (:documentation "No command has this name (a symbol or an external-name
string). Restart USE-VALUE: another name or a command.")
  (:report (lambda (condition stream)
             (format stream "There is no command named ~S."
                     (command-error-name condition)))))

(define-condition unknown-command-group (command-error)
  ((name :initarg :name :reader command-error-name))
  (:documentation "No command group is defined under this name.")
  (:report (lambda (condition stream)
             (format stream "There is no command group named ~S."
                     (command-error-name condition)))))

(define-condition command-group-cycle (command-error)
  ((name :initarg :name :reader command-error-name))
  (:documentation "The includes of the group being defined lead back to it.
The registry is as it was.")
  (:report (lambda (condition stream)
             (format stream "The includes of the command group ~S lead back to it."
                     (command-error-name condition)))))

(define-condition unknown-argument (command-error)
  ((command :initarg :command :reader command-error-command)
   (name :initarg :name :reader command-error-name))
  (:documentation "A key of an invocation names no argument of the command.
Restart SKIP-ARGUMENT: go on without that key.")
  (:report (lambda (condition stream)
             (format stream "~S is not an argument of the command ~S."
                     (command-error-name condition)
                     (command-name (command-error-command condition))))))

(define-condition invalid-argument (command-error)
  ((command :initarg :command :reader command-error-command)
   (argument :initarg :argument :reader command-error-argument)
   (value :initarg :value :reader command-error-value)
   (cause :initarg :cause :initform nil :reader command-error-cause))
  (:documentation "A value does not fit its argument's schema.
COMMAND-ERROR-CAUSE is the schema-protocol issue. Restarts USE-VALUE (another
value, checked again) and DROP-ARGUMENT (leave the argument pending).")
  (:report (lambda (condition stream)
             (let ((cause (command-error-cause condition)))
               (format stream "~S does not fit the argument ~S of the command ~S~@[: ~A~]."
                       (command-error-value condition)
                       (argument-name (command-error-argument condition))
                       (command-name (command-error-command condition))
                       (and (typep cause 'schema-protocol:schema-issue)
                            (schema-protocol:schema-issue-message cause)))))))

(define-condition command-incomplete (command-error)
  ((invocation :initarg :invocation :reader command-error-invocation)
   (missing :initarg :missing :reader command-error-missing))
  (:documentation "RUN-COMMAND was given a pending invocation.
COMMAND-ERROR-MISSING holds the argument objects that are missing. Restart
SUPPLY-ARGUMENTS: a plist; then the run goes on.")
  (:report (lambda (condition stream)
             (format stream "The invocation ~S is incomplete: missing ~{~S~^, ~}."
                     (command-error-invocation condition)
                     (mapcar #'argument-name (command-error-missing condition))))))

(define-condition command-unavailable (command-error)
  ((invocation :initarg :invocation :reader command-error-invocation)
   (reason :initarg :reason :initform nil :reader command-error-reason)
   (decision :initarg :decision :initform nil :reader command-error-decision))
  (:documentation "The command's rule forbids the invocation, or its approval
was denied. COMMAND-ERROR-REASON is the rule's feedback or NIL,
COMMAND-ERROR-DECISION the policy-protocol decision or NIL.")
  (:report (lambda (condition stream)
             (format stream "The command ~S is not available~@[: ~A~]."
                     (first (command-error-invocation condition))
                     (command-error-reason condition)))))

(define-condition command-needs-approval (command-error)
  ((invocation :initarg :invocation :reader command-error-invocation)
   (reason :initarg :reason :initform nil :reader command-error-reason)
   (decision :initarg :decision :initform nil :reader command-error-decision))
  (:documentation "The command's rule asks for approval before the invocation
runs. Restarts APPROVE (run it) and DENY (signal COMMAND-UNAVAILABLE).")
  (:report (lambda (condition stream)
             (format stream "The command ~S needs approval~@[: ~A~]."
                     (first (command-error-invocation condition))
                     (command-error-reason condition)))))

(define-condition command-not-runnable (command-error)
  ((command :initarg :command :reader command-error-command))
  (:documentation "The command declares no :FUNCTION: the consumer was expected
to handle the invocation itself. Restart USE-VALUE: a function to call.")
  (:report (lambda (condition stream)
             (format stream "The command ~S has no function to run."
                     (command-name (command-error-command condition))))))

(define-condition invocation-parse-error (command-error)
  ((text :initarg :text :reader command-error-text)
   (reason :initarg :reason :reader command-error-reason))
  (:documentation "A line is not the text form of an invocation.
COMMAND-ERROR-TEXT is the line, COMMAND-ERROR-REASON a string.")
  (:report (lambda (condition stream)
             (format stream "Cannot parse ~S as an invocation: ~A"
                     (command-error-text condition)
                     (command-error-reason condition)))))

(define-condition unprintable-argument (command-error)
  ((command :initarg :command :reader command-error-command)
   (argument :initarg :argument :reader command-error-argument)
   (value :initarg :value :reader command-error-value))
  (:documentation "A value of an invocation has no text form. Restart
USE-VALUE: the text to print for it.")
  (:report (lambda (condition stream)
             (format stream "The value ~S of the argument ~S of the command ~S has no text form."
                     (command-error-value condition)
                     (argument-name (command-error-argument condition))
                     (command-name (command-error-command condition))))))

;;; Restart functions, in the manner of CL:USE-VALUE: each invokes the restart
;;; of its name that goes with CONDITION and returns NIL when there is none.

(defun invoke-named-restart (name condition &rest arguments)
  (let ((restart (find-restart name condition)))
    (when restart
      (apply #'invoke-restart restart arguments))))

(defun skip-argument (&optional condition)
  "Invoke the SKIP-ARGUMENT restart of an UNKNOWN-ARGUMENT: go on without that
key. Returns NIL when there is no such restart."
  (invoke-named-restart 'skip-argument condition))

(defun drop-argument (&optional condition)
  "Invoke the DROP-ARGUMENT restart of an INVALID-ARGUMENT: leave the argument
pending. Returns NIL when there is no such restart."
  (invoke-named-restart 'drop-argument condition))

(defun supply-arguments (plist &optional condition)
  "Invoke the SUPPLY-ARGUMENTS restart of a COMMAND-INCOMPLETE with PLIST (keys
and values of the missing arguments); the run goes on. Returns NIL when there
is no such restart."
  (invoke-named-restart 'supply-arguments condition plist))

(defun approve (&optional condition)
  "Invoke the APPROVE restart of a COMMAND-NEEDS-APPROVAL: run the command.
Returns NIL when there is no such restart."
  (invoke-named-restart 'approve condition))

(defun deny (&optional condition)
  "Invoke the DENY restart of a COMMAND-NEEDS-APPROVAL: COMMAND-UNAVAILABLE is
signalled. Returns NIL when there is no such restart."
  (invoke-named-restart 'deny condition))
