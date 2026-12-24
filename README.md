# command-protocol

Declared commands for [cl-stack](https://github.com/egao1980/cl-stack): one declaration per operation (name, typed arguments, groups, an availability rule), invocations as plain data, pending arguments and a text form. Menus, palettes, shortcuts, agent tools and command lines are derived from the declaration.

Design: [cl-stack/docs/capabilities/command.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/command.md) (section "K0 contract"). Package `command-protocol`, nickname `stack-command`.

The library is pure and headless: no loop, no window, no thread. It depends on schema-protocol (argument types, validation, coercion), policy-protocol (the availability rule) and sexp-protocol (the safe reader behind the text form).

## Declare

```lisp
(defpackage #:notes (:use #:cl #:command-protocol)
  (:import-from #:policy-protocol #:defpolicy))
(in-package #:notes)

(defun rename-note! (context &key note title)
  (declare (ignore context))
  (list :renamed note title))

(define-command rename-note
    ((note integer :description "The note to rename")
     (title string :min-length 1 :description "The new title"))
  (:documentation "Rename a note")
  (:groups notes)
  (:shortcut "F2")
  (:enabled-when (policy can-edit))      ; a policy-protocol policy, looked up when asked
  (:function rename-note!))              ; optional

(define-command purge-notes ()
  (:effect :destructive)
  (:groups notes))

(define-command-group notes () (:label "Notes") (:order 20))
```

- Arguments are in order, each `(name type &rest slot-options)` in schema-protocol's slot syntax (`:default`, `:optional`, `:description`, `:min-length`, `:minimum`, ...) or a bare name for type `t`. Together they are one schema-protocol schema, `(command-arguments-schema command)`, so `schema-protocol:parse`, `validate` and `dump` work on it.
- Declaring a command defines no function or accessor: arguments may be named `count`, `type` or `position`.
- Options: `:documentation`, `:label`, `:name` (the external name), `:groups`, `:effect` (`:read`, `:write`, `:destructive`; default `:write`), `:shortcut`, `:enabled-when`, `:returns`, `:function`, `:offline` (`:queue`, `:drop`, `:block`).
- Defaults: the external name is the symbol's name in lower case (`"rename-note"`), the label is that name with spaces and a capital (`"Rename note"`), `:offline` is `:block` for a destructive command and `:queue` otherwise.
- `ensure-command` and `ensure-command-group` are the functional forms; `remove-command` and `remove-command-group` take a declaration away. Declaring again replaces in place. `(registry-generation)` grows on each of these calls.
- The registry is one per image, keyed by the command's symbol. External names are unique in the image, case ignored: `(find-command "rename-note")`.
- A refused declaration (a duplicate argument, an unknown option, a bad effect, an `:enabled-when` that is not `(policy name)`, an external name already taken, a group cycle) signals `invalid-command-declaration` or `command-group-cycle` and leaves the registry as it was.

`(group-commands 'notes)` gives a group's own commands in declaration order, then those of the groups it includes, by `:order` and then definition order.

## Invocations

An invocation is the list `(name . plist)`. It can be pending:

```lisp
(validate-invocation '(rename-note :title "Draft" :note "42") :coerce t)
;; => (rename-note :note 42 :title "Draft")

(missing-arguments '(rename-note :note 42))      ; => (#<command-argument :title string>)
(next-argument '(rename-note :note 42))          ; the first of them
(supply-argument '(rename-note :note 42) :title "Draft")
;; => (rename-note :note 42 :title "Draft")
(complete-p *)                                   ; => T
(fits-argument-p 'rename-note :title "")         ; => NIL
```

`validate-invocation` returns the command's symbol and the supplied arguments in declaration order, each value as schema-protocol returns it. Defaults are not added and missing arguments are not an error. It signals `unknown-command` (restart `use-value`), `unknown-argument` (restart `skip-argument`) and `invalid-argument`, once per offending argument (restarts `use-value`, checked again, and `drop-argument`, which leaves the argument pending).

## Availability

```lisp
(defpolicy can-edit ()
  (forbid :id "read-only" :when (mode "read-only") :feedback "The list is read-only")
  (permit :id "editing" :when (mode "edit")))

(defvar *read-only* (make-command-context :facts '((mode "read-only"))))
(defvar *editing* (make-command-context :facts '((mode "edit"))))

(command-availability 'rename-note *read-only*)
;; => :FORBID, "The list is read-only", #<decision :forbid by read-only>

(explain-availability 'rename-note *read-only*)
;; => "Decision: forbid.
;;     Deciding layer: can-edit.
;;     Deciding rule: read-only (forbid) on resource \"*\".
;;     Condition: (mode read-only).
;;     Feedback: The list is read-only"

(available-commands *editing* :groups '(notes))  ; => rename-note, purge-notes (ask stays in)
(command-dependencies 'rename-note)              ; => ("mode")
```

- The effect is `:permit`, `:ask` or `:forbid`, decided by `policy-protocol:evaluate-policy` on the policy the command names. The policy is looked up by name at each call.
- The request the policy sees: the action is the external name; the context is `(context-facts context)` plus `(effect "write")`, one `(group "notes")` per group and one `(argument "note" 42)` per supplied argument whose value is a string, a real or a keyword (as its lower-case name).
- When the command names no policy or no rule decides: `:ask` for a `:destructive` command, `:permit` otherwise.
- A context is `(make-command-context :facts … :groups …)`, `nil` (no facts, every group), or any object with methods on `context-facts` and `context-groups`.
- Conditions of policy-protocol (a policy that does not exist) pass through unchanged.

**The logic backend.** policy-protocol evaluates through a logic-protocol backend. command-protocol does not load one: the program that asks does, for example `(asdf:load-system "logic-backend-datalog")`.

## Run

```lisp
(run-command '(rename-note :note "42" :title "Draft") *editing* :coerce t)
;; => (:RENAMED 42 "Draft")

(handler-bind ((command-incomplete
                 (lambda (condition)
                   (supply-arguments '(:title "Final") condition))))
  (run-command '(rename-note :note 42) *editing*))
;; => (:RENAMED 42 "Final")
```

`run-command` validates, then signals `command-incomplete` when arguments are missing (restart `supply-arguments`), `command-unavailable` on `:forbid`, `command-needs-approval` on `:ask` (restarts `approve` and `deny`), `command-not-runnable` when the command has no `:function` (restart `use-value`), and at last calls the function with the context and the arguments as keywords, defaults included. A consumer may also ignore `:function` and route the invocation as a message.

## Text form

```lisp
(parse-invocation "rename-note 42 \"Draft\"")     ; => (rename-note :note 42 :title "Draft")
(parse-invocation "rename-note :title \"Draft\"") ; => (rename-note :title "Draft"), pending
(unparse-invocation '(rename-note :title "Draft" :note 42))
;; => "rename-note :note 42 :title \"Draft\""
```

The text form is the invocation as Lisp data without the outer parentheses: the external name, positional values in declaration order, then `:name value` pairs. It is read with sexp-protocol's safe reader, so nothing is interned or evaluated. A bare word is its lower-case name as a string. The result is validated with coercion. Text that cannot be read signals `invocation-parse-error`; a value with no text form signals `unprintable-argument` (restart `use-value`). It is for logs, replay, a palette's input line and agents; it is not a shell syntax.

## Conditions

All are `command-error`s: `invalid-command-declaration`, `unknown-command`, `unknown-command-group`, `command-group-cycle`, `unknown-argument`, `invalid-argument`, `command-incomplete`, `command-unavailable`, `command-needs-approval`, `command-not-runnable`, `invocation-parse-error`, `unprintable-argument`. The restarts `skip-argument`, `drop-argument`, `supply-arguments`, `approve` and `deny` are exported symbols and functions of `command-protocol`; `use-value` is `cl:use-value`.

## Tests

```sh
cl-repo sync
cl-repo test
```

## License

MIT. See [LICENSE](LICENSE).
