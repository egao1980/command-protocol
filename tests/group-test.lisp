(in-package #:command-protocol/tests)

;;;; Groups: readers and defaults, group-commands order, groups defined after
;;;; their commands, cycles.

(deftest group-readers
  (let ((group (find-command-group 'browse)))
    (ok (typep group 'command-group))
    (ok (eq 'browse (group-name group)))
    (ok (equal "Browse" (group-label group)))
    (ok (= 10 (group-order group)))
    (ok (null (group-includes group)))
    (ok (equal "Finding items" (group-documentation group))))
  (let ((group (find-command-group 'edit)))
    (ok (= 20 (group-order group)))
    (ok (equal '(clipboard) (group-includes group))))
  (ok (equal '(edit browse danger labels)
             (group-includes (find-command-group 'everything)))))

(deftest group-defaults
  (testing "the label follows the command rule"
    (ok (equal "Edit" (group-label (find-command-group 'edit))))
    (ok (equal "Danger" (group-label (find-command-group 'danger))))
    (define-command-group scratch-many-words-here ())
    (ok (equal "Scratch many words here"
               (group-label (find-command-group 'scratch-many-words-here)))))
  (testing "the order is 0"
    (ok (zerop (group-order (find-command-group 'danger))))
    (ok (zerop (group-order (find-command-group 'everything))))))

(deftest group-ensure-command-group
  (ensure-command-group 'scratch-g1 :includes '(scratch-g2) :label "One" :order 5
                                    :documentation "The first")
  (let ((group (find-command-group 'scratch-g1)))
    (ok (typep group 'command-group))
    (ok (eq 'scratch-g1 (group-name group)))
    (ok (equal '(scratch-g2) (group-includes group)))
    (ok (equal "One" (group-label group)))
    (ok (= 5 (group-order group)))
    (ok (equal "The first" (group-documentation group))))
  (testing "defining it again replaces it"
    (ensure-command-group 'scratch-g1 :label "Uno")
    (let ((group (find-command-group 'scratch-g1)))
      (ok (equal "Uno" (group-label group)))
      (ok (null (group-includes group))))))

(deftest group-find-and-remove
  (testing "an unknown group"
    (ok (signals (find-command-group 'scratch-g1) 'unknown-command-group))
    (ok (eq 'scratch-g1
            (command-error-name (signalled (find-command-group 'scratch-g1)))))
    (ok (null (find-command-group 'scratch-g1 :errorp nil)))
    (ok (null (find-command-group 'clipboard :errorp nil))))
  (testing "all-command-groups"
    (let ((groups (all-command-groups)))
      (ok (every (lambda (group) (typep group 'command-group)) groups))
      (ok (subsetp '(browse edit danger labels everything)
                   (mapcar #'group-name groups)))
      (ok (not (member 'scratch-g1 (mapcar #'group-name groups))))))
  (testing "remove-command-group"
    (define-command-group scratch-g1 ())
    (ok (member 'scratch-g1 (mapcar #'group-name (all-command-groups))))
    (ok (find-command-group 'scratch-g1))
    (remove-command-group 'scratch-g1)
    (ok (null (find-command-group 'scratch-g1 :errorp nil)))
    (ok (not (member 'scratch-g1 (mapcar #'group-name (all-command-groups)))))))

(deftest group-generation-grows
  (let ((generation (registry-generation)))
    (flet ((grown-p ()
             (let ((now (registry-generation)))
               (prog1 (> now generation)
                 (setf generation now)))))
      (ensure-command-group 'scratch-g1)
      (ok (grown-p) "ensure-command-group")
      (ensure-command-group 'scratch-g1 :label "Again")
      (ok (grown-p) "ensure-command-group of a defined group")
      (define-command-group scratch-g2 ())
      (ok (grown-p) "define-command-group")
      (remove-command-group 'scratch-g1)
      (ok (grown-p) "remove-command-group"))))

(deftest group-commands-of-the-fixtures
  (testing "own commands in declaration order"
    (ok (equal '(rename-item delete-item move-item)
               (command-names (group-commands 'edit))))
    (ok (equal '(search-items count-items) (command-names (group-commands 'browse)))))
  (testing "a command in several groups"
    (ok (equal '(delete-item) (command-names (group-commands 'danger)))))
  (testing "a group object"
    (ok (equal '(tag-item)
               (command-names (group-commands (find-command-group 'labels))))))
  (testing "commands are command objects"
    (ok (eq (find-command 'delete-item) (first (group-commands 'danger)))))
  (testing "included groups by :order, then definition order, each command once"
    (ok (equal '(delete-item tag-item search-items count-items rename-item move-item)
               (command-names (group-commands 'everything))))))

(deftest group-commands-order
  (ensure-command 'scratch-a :arguments '() :groups '(scratch-top))
  (ensure-command 'scratch-b :arguments '() :groups '(scratch-low scratch-high))
  (ensure-command 'scratch-c :arguments '() :groups '(scratch-high))
  (ensure-command 'scratch-d :arguments '() :groups '(scratch-low))
  (ensure-command 'scratch-e :arguments '() :groups '(scratch-top scratch-deep))
  (define-command-group scratch-deep ())
  (define-command-group scratch-high ()
    (:order 9))
  (define-command-group scratch-low (scratch-deep)
    (:order 2.5))
  ;; SCRATCH-X is not defined: skipped.
  (define-command-group scratch-top (scratch-high scratch-x scratch-low))
  (ok (equal '(scratch-e) (command-names (group-commands 'scratch-deep))))
  (ok (equal '(scratch-b scratch-c) (command-names (group-commands 'scratch-high))))
  (testing "own commands, then the included groups' commands"
    (ok (equal '(scratch-b scratch-d scratch-e)
               (command-names (group-commands 'scratch-low)))))
  (testing "own first, includes by :order, depth first, each command once"
    (ok (equal '(scratch-a scratch-e scratch-b scratch-d scratch-c)
               (command-names (group-commands 'scratch-top)))))
  (testing "the same through the group object"
    (ok (equal '(scratch-a scratch-e scratch-b scratch-d scratch-c)
               (command-names (group-commands (find-command-group 'scratch-top)))))))

(deftest group-commands-same-order-by-definition
  (ensure-command 'scratch-a :arguments '() :groups '(scratch-tie-b))
  (ensure-command 'scratch-b :arguments '() :groups '(scratch-tie-a))
  (define-command-group scratch-tie-a ())
  (define-command-group scratch-tie-b ())
  (define-command-group scratch-top (scratch-tie-b scratch-tie-a))
  (ok (equal '(scratch-b scratch-a) (command-names (group-commands 'scratch-top)))))

(deftest group-defined-after-its-commands
  (ensure-command 'scratch-a :arguments '() :groups '(scratch-late scratch-x))
  (ensure-command 'scratch-b :arguments '() :groups '(scratch-late))
  (ok (null (find-command-group 'scratch-late :errorp nil)))
  (define-command-group scratch-late ())
  (ok (equal '(scratch-a scratch-b) (command-names (group-commands 'scratch-late))))
  (testing "a group that is never defined"
    (ok (equal '(scratch-late scratch-x) (command-groups (find-command 'scratch-a))))
    (ok (null (find-command-group 'scratch-x :errorp nil)))))

(deftest group-membership-follows-the-commands
  (define-command-group scratch-g1 ())
  (define-command-group scratch-g2 ())
  (ok (null (group-commands 'scratch-g1)))
  (ensure-command 'scratch-a :arguments '() :groups '(scratch-g1))
  (ensure-command 'scratch-b :arguments '() :groups '(scratch-g1 scratch-g2))
  (ok (equal '(scratch-a scratch-b) (command-names (group-commands 'scratch-g1))))
  (testing "a redefined command"
    (ensure-command 'scratch-a :arguments '() :groups '(scratch-g2))
    (ok (equal '(scratch-b) (command-names (group-commands 'scratch-g1))))
    (ok (equal '(scratch-a scratch-b) (command-names (group-commands 'scratch-g2)))))
  (testing "a removed command"
    (remove-command 'scratch-b)
    (ok (null (group-commands 'scratch-g1)))
    (ok (equal '(scratch-a) (command-names (group-commands 'scratch-g2))))))

(deftest group-cycle-to-itself
  (let ((before (registry-snapshot)))
    (ok (signals (ensure-command-group 'scratch-x :includes '(scratch-x))
            'command-group-cycle))
    (ok (signals (eval '(define-command-group scratch-x (scratch-g1 scratch-x)))
            'command-group-cycle))
    (let ((condition (signalled (ensure-command-group 'scratch-x :includes '(scratch-x)))))
      (ok (typep condition 'command-error))
      (ok (eq 'scratch-x (command-error-name condition))))
    (ok (equal before (registry-snapshot)))
    (ok (null (find-command-group 'scratch-x :errorp nil)))))

(deftest group-cycle-through-other-groups
  (testing "an include that is not defined yet is no cycle"
    (ensure-command-group 'scratch-x :includes '(scratch-y))
    (ok (equal '(scratch-y) (group-includes (find-command-group 'scratch-x)))))
  (testing "two groups"
    (let ((before (registry-snapshot)))
      (ok (signals (ensure-command-group 'scratch-y :includes '(scratch-x))
              'command-group-cycle))
      (ok (equal before (registry-snapshot)))
      (ok (null (find-command-group 'scratch-y :errorp nil)))))
  (testing "three groups, closed by a redefinition"
    (ensure-command-group 'scratch-y :includes '(scratch-top))
    (ensure-command-group 'scratch-top :label "Top")
    (ensure-command 'scratch-a :arguments '() :groups '(scratch-top))
    (let ((before (registry-snapshot)))
      (ok (signals (ensure-command-group 'scratch-top :includes '(scratch-g1 scratch-x))
              'command-group-cycle))
      (ok (equal before (registry-snapshot)))
      (ok (null (group-includes (find-command-group 'scratch-top))))
      (ok (equal "Top" (group-label (find-command-group 'scratch-top))))
      (ok (equal '(scratch-a) (command-names (group-commands 'scratch-x)))))))
