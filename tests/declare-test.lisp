(in-package #:command-protocol/tests)

;;;; Declaration: define-command, ensure-command, readers, defaults, the
;;;; registry, redefinition, the generation, refused declarations.

(deftest declare-define-command-registers
  (let ((command (define-command scratch-a
                     ((item integer)
                      (name string :min-length 1))
                   (:documentation "A scratch command")
                   (:groups scratch-g1))))
    (ok (typep command 'command))
    (ok (eq command (find-command 'scratch-a)))
    (ok (eq 'scratch-a (command-name command)))
    (ok (member 'scratch-a (command-names (all-commands))))
    (ok (equal "A scratch command" (command-documentation command)))
    (ok (equal '(scratch-g1) (command-groups command)))
    (ok (equal '(:item :name)
               (mapcar #'argument-name (command-arguments command))))))

(deftest declare-ensure-command-registers
  (let ((command (ensure-command 'scratch-a
                                 :arguments '((item integer)
                                              (name string :min-length 1))
                                 :groups '(scratch-g1)
                                 :enabled-when '(policy item-rules))))
    (ok (typep command 'command))
    (ok (eq command (find-command 'scratch-a)))
    (ok (eq 'scratch-a (command-name command)))
    (ok (equal '(:item :name)
               (mapcar #'argument-name (command-arguments command))))
    (ok (equal '(scratch-g1) (command-groups command)))))

(deftest declare-ensure-command-keywords
  (let ((command (ensure-command 'scratch-a
                                 :arguments '((item integer :description "Which one")
                                              (name string :min-length 1))
                                 :documentation "A scratch command"
                                 :label "Scratch it"
                                 :external-name "scratch"
                                 :groups '(scratch-g1 scratch-g2)
                                 :effect :read
                                 :shortcut "Ctrl+S"
                                 :enabled-when '(policy item-rules)
                                 :returns 'string
                                 :function 'rename-item!
                                 :offline :drop)))
    (ok (equal "A scratch command" (command-documentation command)))
    (ok (equal "Scratch it" (command-label command)))
    (ok (equal "scratch" (command-external-name command)))
    (ok (eq command (find-command "scratch")))
    (ok (equal '(scratch-g1 scratch-g2) (command-groups command)))
    (ok (eq :read (command-effect command)))
    (ok (equal "Ctrl+S" (command-shortcut command)))
    (ok (eq 'item-rules (second (command-enabled-when command))))
    (ok (eq 'string (command-returns command)))
    (ok (equal '(:renamed 1 "a")
               (funcall (command-function command) nil :item 1 :name "a")))
    (ok (eq :drop (command-offline command)))))

(deftest declare-readers
  (let ((command (find-command 'rename-item)))
    (ok (eq 'rename-item (command-name command)))
    (ok (equal "rename-item" (command-external-name command)))
    (ok (equal "Rename an item" (command-documentation command)))
    (ok (equal '(edit) (command-groups command)))
    (ok (eq :write (command-effect command)))
    (ok (equal "F2" (command-shortcut command)))
    (let ((rule (command-enabled-when command)))
      (ok (= 2 (length rule)))
      (ok (string= "POLICY" (first rule)))
      (ok (eq 'item-rules (second rule))))
    (ok (equal '(:renamed 7 "Draft")
               (funcall (command-function command) nil :item 7 :name "Draft")))
    (ok (= 2 (length (command-arguments command))))
    (ok (every (lambda (argument) (typep argument 'command-argument))
               (command-arguments command))))
  (let ((command (find-command 'search-items)))
    (ok (equal "search" (command-external-name command)))
    (ok (equal "Find items" (command-label command)))
    (ok (eq :read (command-effect command)))
    (ok (eq 'list (command-returns command)))
    (ok (eq :drop (command-offline command)))
    (ok (equal '(browse) (command-groups command))))
  (ok (equal '(edit danger) (command-groups (find-command 'delete-item))))
  (ok (null (command-function (find-command 'move-item))))
  (ok (null (command-enabled-when (find-command 'search-items)))))

(deftest declare-defaults
  (testing "the external name is the symbol's name in lower case"
    (ok (equal "rename-item" (command-external-name (find-command 'rename-item))))
    (ok (equal "count-items" (command-external-name (find-command 'count-items)))))
  (testing "the label is that name with hyphens as spaces, first letter upper case"
    (ok (equal "Rename item" (command-label (find-command 'rename-item))))
    (ok (equal "Delete item" (command-label (find-command 'delete-item))))
    (let ((command (ensure-command 'scratch-purge-all-items :arguments '())))
      (ok (equal "scratch-purge-all-items" (command-external-name command)))
      (ok (equal "Scratch purge all items" (command-label command)))))
  (testing "the effect is :write"
    (ok (eq :write (command-effect (find-command 'move-item))))
    (ok (eq :write (command-effect (ensure-command 'scratch-a :arguments '())))))
  (testing ":offline is :block for a destructive command and :queue otherwise"
    (ok (eq :block (command-offline (find-command 'delete-item))))
    (ok (eq :queue (command-offline (find-command 'rename-item))))
    (ok (eq :queue (command-offline (find-command 'count-items))))
    (ok (eq :block (command-offline
                    (ensure-command 'scratch-b :arguments '() :effect :destructive))))
    (ok (eq :queue (command-offline
                    (ensure-command 'scratch-c :arguments '() :effect :destructive
                                               :offline :queue))))))

(deftest declare-argument-readers
  (destructuring-bind (item name)
      (command-arguments (find-command 'rename-item))
    (ok (eq :item (argument-name item)))
    (ok (eq :name (argument-name name)))
    (ok (equal '(integer :description "The item to rename") (argument-schema item)))
    (ok (equal '(string :min-length 1 :description "The new name")
               (argument-schema name)))
    (ok (equal "The item to rename" (argument-documentation item)))
    (ok (equal "The new name" (argument-documentation name)))
    (ok (not (argument-optional-p item)))
    (ok (not (argument-optional-p name))))
  (destructuring-bind (query scope limit)
      (command-arguments (find-command 'search-items))
    (ok (equal '(:query :scope :limit)
               (mapcar #'argument-name (list query scope limit))))
    (ok (not (argument-optional-p query)))
    (testing "optional with a :default or with :optional t"
      (ok (argument-optional-p scope))
      (ok (argument-optional-p limit)))
    (ok (eq :all (argument-default scope)))
    (ok (equal '((member :all :open :done) :default :all) (argument-schema scope))))
  (testing "a bare name is an argument of type t"
    (let ((note (fourth (command-arguments (find-command 'tag-item)))))
      (ok (eq :note (argument-name note)))
      (ok (eq t (first (argument-schema note))))
      (ok (not (argument-optional-p note))))))

(deftest declare-arguments-are-a-schema
  (let ((schema (command-arguments-schema (find-command 'search-items))))
    (testing "schema-protocol parses, coerces and adds the defaults"
      (ok (plist-equal
           '(:query "milk" :scope :all :limit 5)
           (schema-protocol:dump
            (schema-protocol:parse schema '(:query "milk" :limit "5") :coerce t)
            :as :plist)))
      (ok (plist-equal
           '(:query "milk" :scope :done)
           (schema-protocol:dump
            (schema-protocol:parse schema '(:query "milk" :scope :done))
            :as :plist))))
    (testing "schema-protocol reports what does not fit"
      (ok (signals (schema-protocol:parse schema '(:query ""))
              'schema-protocol:schema-validation-error))
      (ok (signals (schema-protocol:parse schema '(:scope :all))
              'schema-protocol:schema-validation-error))))
  (testing "arguments named like common-lisp functions"
    (ok (plist-equal
         '(:type :done :count 3)
         (schema-protocol:dump
          (schema-protocol:parse (command-arguments-schema (find-command 'count-items))
                                 '(:type "done" :count "3") :coerce t)
          :as :plist)))))

(deftest declare-argument-names
  (testing "names of common-lisp functions are allowed"
    (ok (equal '(:type :count)
               (mapcar #'argument-name (command-arguments (find-command 'count-items)))))
    (ok (equal '(:item :position)
               (mapcar #'argument-name (command-arguments (find-command 'move-item)))))
    (let ((command (define-command scratch-a
                       ((count integer)
                        (type string)
                        (position integer :optional t)
                        length))))
      (ok (equal '(:count :type :position :length)
                 (mapcar #'argument-name (command-arguments command))))))
  (testing "a declaration defines no function in the caller's package"
    (ok (not (fboundp 'item)))
    (ok (not (fboundp 'query)))
    (ok (not (fboundp 'scope)))
    (ok (not (fboundp 'pinned)))
    (ok (not (fboundp '(setf item))))
    (ok (eq #'cl:count (fdefinition 'count)))))

(deftest declare-find-command
  (let ((command (find-command 'rename-item)))
    (ok (typep command 'command))
    (testing "by external name"
      (ok (eq command (find-command "rename-item")))
      (ok (eq (find-command 'search-items) (find-command "search"))))
    (testing "a command is its own designator"
      (ok (eq command (find-command command)))))
  (testing "an unknown name"
    (ok (signals (find-command 'scratch-a) 'unknown-command))
    (ok (signals (find-command "no-such-command") 'unknown-command))
    (ok (eq 'scratch-a (command-error-name (signalled (find-command 'scratch-a)))))
    (ok (null (find-command 'scratch-a :errorp nil)))
    (ok (null (find-command "no-such-command" :errorp nil)))))

(deftest declare-all-commands-order
  (ok (equal *fixture-commands* (fixture-names (all-commands))))
  (ensure-command 'scratch-a :arguments '())
  (ensure-command 'scratch-b :arguments '())
  (let ((names (command-names (all-commands))))
    (ok (every (lambda (command) (typep command 'command)) (all-commands)))
    (ok (< (position 'tag-item names)
           (position 'scratch-a names)
           (position 'scratch-b names)))))

(deftest declare-redefinition-in-place
  (ensure-command 'scratch-a :arguments '((item integer)) :documentation "first")
  (ensure-command 'scratch-b :arguments '())
  (ensure-command 'scratch-c :arguments '())
  (let ((before (command-names (all-commands))))
    (ensure-command 'scratch-a :arguments '((item integer) (name string))
                               :documentation "second")
    (ok (equal before (command-names (all-commands))))
    (ok (equal "second" (command-documentation (find-command 'scratch-a))))
    (ok (equal '(:item :name)
               (mapcar #'argument-name (command-arguments (find-command 'scratch-a)))))
    (define-command scratch-b ((item integer))
      (:documentation "third"))
    (ok (equal before (command-names (all-commands))))
    (ok (equal "third" (command-documentation (find-command 'scratch-b))))))

(deftest declare-generation-grows
  (let ((generation (registry-generation)))
    (ok (integerp generation))
    (flet ((grown-p ()
             (let ((now (registry-generation)))
               (prog1 (> now generation)
                 (setf generation now)))))
      (ensure-command 'scratch-a :arguments '())
      (ok (grown-p) "ensure-command")
      (ensure-command 'scratch-a :arguments '() :documentation "again")
      (ok (grown-p) "ensure-command of a declared command")
      (define-command scratch-b ())
      (ok (grown-p) "define-command")
      (remove-command 'scratch-a)
      (ok (grown-p) "remove-command")
      (ok (= generation (registry-generation)) "reading it changes nothing"))))

(deftest declare-remove-command
  (ensure-command 'scratch-a :arguments '() :external-name "scratch")
  (ok (find-command 'scratch-a))
  (remove-command 'scratch-a)
  (ok (null (find-command 'scratch-a :errorp nil)))
  (ok (null (find-command "scratch" :errorp nil)))
  (ok (not (member 'scratch-a (command-names (all-commands)))))
  (ok (signals (find-command 'scratch-a) 'unknown-command))
  (testing "the name is free again"
    (ok (typep (ensure-command 'scratch-b :arguments '() :external-name "scratch")
               'command))))

(deftest-parametrize declare-refused
    ((thunk)
     :ids ("duplicate-argument" "duplicate-argument-by-name" "unknown-option"
           "effect" "offline" "enabled-when-tag" "enabled-when-symbol"
           "external-name-taken" "external-name-taken-by-default")
     ((lambda ()
        (ensure-command 'scratch-a :arguments '((item integer) (item string)))))
     ((lambda ()
        (ensure-command 'scratch-a :arguments '((item integer) (:item string)))))
     ((lambda ()
        (eval '(define-command scratch-a ((item integer))
                (:colour :red)))))
     ((lambda ()
        (ensure-command 'scratch-a :arguments '() :effect :explode)))
     ((lambda ()
        (ensure-command 'scratch-a :arguments '() :offline :sometimes)))
     ((lambda ()
        (ensure-command 'scratch-a :arguments '() :enabled-when '(rule item-rules))))
     ((lambda ()
        (ensure-command 'scratch-a :arguments '() :enabled-when 'item-rules)))
     ((lambda ()
        (ensure-command 'scratch-a :arguments '() :external-name "search")))
     ((lambda ()
        (ensure-command 'scratch-a :arguments '() :external-name "rename-item"))))
  (let ((before (registry-snapshot)))
    (ok (signals (funcall thunk) 'invalid-command-declaration))
    (testing "the registry is as it was"
      (ok (equal before (registry-snapshot)))
      (ok (null (find-command 'scratch-a :errorp nil))))
    (let ((condition (signalled (funcall thunk))))
      (ok (typep condition 'command-error))
      (ok (eq 'scratch-a (command-error-name condition)))
      (ok (command-error-reason condition)))))

(deftest declare-refused-redefinition-keeps-the-old-one
  (ensure-command 'scratch-a :arguments '((item integer)) :documentation "kept")
  (let ((before (registry-snapshot)))
    (ok (signals (ensure-command 'scratch-a :arguments '((item integer) (item integer))
                                            :documentation "refused")
            'invalid-command-declaration))
    (ok (signals (eval '(define-command scratch-a ()
                         (:effect :explode)))
                 'invalid-command-declaration))
    (ok (equal before (registry-snapshot)))
    (ok (equal "kept" (command-documentation (find-command 'scratch-a))))
    (ok (equal '(:item)
               (mapcar #'argument-name (command-arguments (find-command 'scratch-a)))))))

(deftest declare-same-external-name-on-redefinition
  (ensure-command 'scratch-a :arguments '() :external-name "scratch")
  (ok (typep (ensure-command 'scratch-a :arguments '((item integer))
                                        :external-name "scratch")
             'command))
  (ok (eq (find-command 'scratch-a) (find-command "scratch"))))

(deftest-parametrize declare-conditions-are-command-errors
    ((type)
     ('invalid-command-declaration)
     ('unknown-command)
     ('unknown-command-group)
     ('command-group-cycle)
     ('unknown-argument)
     ('invalid-argument)
     ('command-incomplete)
     ('command-unavailable)
     ('command-needs-approval)
     ('command-not-runnable)
     ('invocation-parse-error)
     ('unprintable-argument))
  (ok (subtypep type 'command-error))
  (ok (subtypep type 'error)))
