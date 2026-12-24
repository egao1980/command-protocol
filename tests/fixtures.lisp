(in-package #:command-protocol/tests)

;;;; The fixture set: an item list with rename, delete, move, search, count
;;;; and tag, the groups they are in and the policy they share.
;;;;
;;;; The command registry is one per image. Tests declare extra commands and
;;;; groups only under the names in *SCRATCH-COMMANDS* and *SCRATCH-GROUPS*;
;;;; the SCRATCH fixture removes them after every test.

;;; Functions behind the commands. Each records its call in *CALLS*.

(defvar *calls* '()
  "The calls the fixture functions received, newest first.")

(defun rename-item! (context &key item name)
  (push (list 'rename-item item name) *calls*)
  (values (list :renamed item name) context))

(defun delete-item! (context &key item)
  (declare (ignore context))
  (push (list 'delete-item item) *calls*)
  (list :deleted item))

(defun search-items! (context &key query (scope :unset) (limit :unset))
  (declare (ignore context))
  (push (list 'search-items query scope limit) *calls*)
  (list :search query scope limit))

(defun count-items! (context &rest arguments)
  (declare (ignore context))
  (push (list* 'count-items arguments) *calls*)
  arguments)

(defun tag-item! (context &key item tag pinned note)
  (declare (ignore context))
  (push (list 'tag-item item tag pinned note) *calls*)
  (list :tagged item tag pinned note))

;;; Policies.

(defpolicy item-rules ()
  (forbid :id "read-only" :when (mode "read-only")
          :feedback "The list is read-only")
  (forbid :id "needs-selection" :action "delete-*"
          :when (not (>= (selected-count) 1))
          :feedback "Select an item first")
  (ask :id "confirm-delete" :when (effect "destructive")
       :feedback "Deleting cannot be undone")
  (permit :id "editing" :when (mode "edit")))

(defpolicy quiet-rules ()
  (forbid :id "frozen" :when (mode "frozen") :feedback "The list is frozen"))

(defpolicy permissive-rules ()
  (permit :id "anything"))

(defpolicy flip-rules ()
  (permit :id "on"))

(defpolicy fact-rules ()
  (forbid :id "taken-name" :when (argument "name" "secret")
          :feedback "That name is taken")
  (forbid :id "locked-item" :when (argument "item" 13)
          :feedback "Item 13 is locked")
  (forbid :id "done-scope" :when (argument "scope" "done")
          :feedback "Done items do not change")
  (forbid :id "frozen-group" :when (group "scratch-frozen")
          :feedback "This group is frozen")
  (forbid :id "no-reads" :action "scratch-reader*" :when (effect "read")
          :feedback "Reading is off")
  (forbid :id "busy" :when (busy "yes") :feedback "Busy")
  (permit :id "otherwise"))

;;; Commands, in this order. The groups are defined after them.

(define-command rename-item
    ((item integer :description "The item to rename")
     (name string :min-length 1 :description "The new name"))
  (:documentation "Rename an item")
  (:groups edit)
  (:effect :write)
  (:shortcut "F2")
  (:enabled-when (policy item-rules))
  (:function rename-item!))

(define-command delete-item
    ((item integer :description "The item to delete"))
  (:documentation "Delete an item")
  (:groups edit danger)
  (:effect :destructive)
  (:enabled-when (policy item-rules))
  (:function delete-item!))

;; No :effect, no :function; POSITION names a common-lisp function.
(define-command move-item
    ((item integer)
     (position integer :minimum 0))
  (:groups edit)
  (:enabled-when (policy item-rules)))

(define-command search-items
    ((query string :min-length 1 :description "Text to look for")
     (scope (member :all :open :done) :default :all)
     (limit integer :optional t :minimum 1))
  (:documentation "Search the items")
  (:name "search")
  (:label "Find items")
  (:groups browse)
  (:effect :read)
  (:returns list)
  (:offline :drop)
  (:function search-items!))

;; TYPE and COUNT name common-lisp functions.
(define-command count-items
    ((type (member :open :done) :default :open)
     (count integer :optional t))
  (:groups browse)
  (:effect :read)
  (:function count-items!))

;; NOTE is a bare name: type T.
(define-command tag-item
    ((item integer)
     (tag string :min-length 1)
     (pinned boolean :optional t)
     note)
  (:groups labels)
  (:function tag-item!))

(defparameter *fixture-commands*
  '(rename-item delete-item move-item search-items count-items tag-item)
  "The fixture commands in declaration order.")

;;; Groups. CLIPBOARD is never defined.

(define-command-group browse ()
  (:label "Browse")
  (:order 10)
  (:documentation "Finding items"))

(define-command-group edit (clipboard)
  (:order 20))

(define-command-group danger ())

(define-command-group labels ())

(define-command-group everything (edit browse danger labels))

;;; Scratch names and their cleanup.

(defparameter *scratch-commands*
  '(scratch-a scratch-b scratch-c scratch-d scratch-e scratch-probe
    scratch-purge-all-items))

(defparameter *scratch-groups*
  '(scratch-g1 scratch-g2 scratch-top scratch-low scratch-high scratch-deep
    scratch-late scratch-x scratch-y scratch-frozen scratch-tie-a
    scratch-tie-b scratch-many-words-here))

(deffixture scratch ()
  "Removes the scratch commands and groups a test declared."
  (yield)
  (dolist (name *scratch-commands*)
    (when (find-command name :errorp nil)
      (remove-command name)))
  (dolist (name *scratch-groups*)
    (when (find-command-group name :errorp nil)
      (remove-command-group name))))

(use-fixtures :each scratch)

;;; Contexts.

(defun item-context (mode &key (selected 1) groups)
  "A context for ITEM-RULES: the list's MODE and how many items are selected."
  (make-command-context
   :facts (list (list 'mode mode) (list 'selected-count selected))
   :groups groups))

;;; Helpers.

(defun command-names (commands)
  (mapcar #'command-name commands))

(defun fixture-names (commands)
  "The names of COMMANDS that are fixture commands, in the order given."
  (remove-if-not (lambda (name) (member name *fixture-commands*))
                 (command-names commands)))

(defun registry-snapshot ()
  (list (command-names (all-commands))
        (mapcar #'group-name (all-command-groups))))

(defun argument-key (argument)
  "The keyword of ARGUMENT: a command-argument object or a name."
  (if (typep argument 'command-argument)
      (argument-name argument)
      (intern (string argument) :keyword)))

(defun argument-keys (arguments)
  (mapcar #'argument-key arguments))

(defun same-command-p (designator name)
  "True when DESIGNATOR (a command or its name) is the command NAME."
  (eq (find-command designator) (find-command name)))

(defun plist-equal (a b)
  "True when the plists A and B have the same keys with EQUAL values."
  (and (= (length a) (length b))
       (loop for (key value) on a by #'cddr
             always (equal value (getf b key '#:absent)))))

(defun same-set-p (a b)
  "True when the lists A and B hold the same elements, each once."
  (and (= (length a) (length b))
       (null (set-difference a b))
       (null (set-difference b a))))

(defun call-signalled (thunk)
  (handler-case (progn (funcall thunk) nil)
    (error (condition) condition)))

(defmacro signalled (&body body)
  "The error BODY signals, or NIL when it returns."
  `(call-signalled (lambda () ,@body)))

(defun call-invoking (type restart arguments thunk)
  (handler-bind ((error (lambda (condition)
                          (when (typep condition type)
                            (let ((found (find-restart restart condition)))
                              (when found
                                (apply #'invoke-restart found arguments)))))))
    (funcall thunk)))

(defmacro invoking ((type restart &rest arguments) &body body)
  "Runs BODY; on each error of TYPE invokes RESTART with ARGUMENTS.
When the restart is not there the error goes on to the caller."
  `(call-invoking ',type ',restart (list ,@arguments) (lambda () ,@body)))
