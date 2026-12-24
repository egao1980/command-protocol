(defpackage #:command-protocol
  (:nicknames #:stack-command)
  (:use #:cl)
  (:export
   ;; declaration
   #:define-command
   #:ensure-command
   #:command
   #:command-name
   #:command-external-name
   #:command-arguments
   #:command-arguments-schema
   #:command-documentation
   #:command-label
   #:command-groups
   #:command-effect
   #:command-shortcut
   #:command-enabled-when
   #:command-returns
   #:command-function
   #:command-offline
   #:command-argument
   #:argument-name
   #:argument-schema
   #:argument-documentation
   #:argument-default
   #:argument-optional-p
   ;; registry
   #:find-command
   #:all-commands
   #:remove-command
   #:registry-generation
   ;; groups
   #:define-command-group
   #:ensure-command-group
   #:command-group
   #:group-name
   #:group-label
   #:group-order
   #:group-includes
   #:group-documentation
   #:find-command-group
   #:all-command-groups
   #:remove-command-group
   #:group-commands
   ;; invocation
   #:make-invocation
   #:invocation-name
   #:invocation-command
   #:invocation-arguments
   #:validate-invocation
   #:missing-arguments
   #:next-argument
   #:complete-p
   #:supply-argument
   #:fits-argument-p
   ;; availability
   #:command-context
   #:make-command-context
   #:context-facts
   #:context-groups
   #:command-availability
   #:explain-availability
   #:available-commands
   #:command-dependencies
   ;; running
   #:run-command
   ;; text form
   #:parse-invocation
   #:unparse-invocation
   ;; conditions
   #:command-error
   #:invalid-command-declaration
   #:unknown-command
   #:unknown-command-group
   #:command-group-cycle
   #:unknown-argument
   #:invalid-argument
   #:command-incomplete
   #:command-unavailable
   #:command-needs-approval
   #:command-not-runnable
   #:invocation-parse-error
   #:unprintable-argument
   #:command-error-name
   #:command-error-reason
   #:command-error-command
   #:command-error-argument
   #:command-error-value
   #:command-error-cause
   #:command-error-invocation
   #:command-error-missing
   #:command-error-decision
   #:command-error-text
   ;; restarts (use-value is cl:use-value)
   #:skip-argument
   #:drop-argument
   #:supply-arguments
   #:approve
   #:deny))
