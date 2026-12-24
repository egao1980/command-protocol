(in-package #:command-protocol/tests)

;;;; Availability: the context, the effect with its reason and decision, the
;;;; request a policy sees, the explanation, available-commands,
;;;; command-dependencies.

(defclass list-view ()
  ((mode :initarg :mode :reader view-mode)
   (groups :initarg :groups :initform '() :reader view-groups))
  (:documentation "A consumer's own context object: the two methods below."))

(defmethod context-facts ((view list-view))
  (list (list 'mode (view-mode view)) (list 'selected-count 1)))

(defmethod context-groups ((view list-view))
  (view-groups view))

(defun availability (designator context)
  "The three values of command-availability as a list."
  (multiple-value-list (command-availability designator context)))

(deftest availability-context
  (let ((context (make-command-context :facts '((mode "edit") (selected-count 2))
                                       :groups '(edit browse))))
    (ok (typep context 'command-context))
    (ok (equal '((mode "edit") (selected-count 2)) (context-facts context)))
    (ok (equal '(edit browse) (context-groups context))))
  (let ((context (make-command-context)))
    (ok (null (context-facts context)))
    (ok (null (context-groups context))))
  (testing "the NIL context has no facts"
    (ok (null (context-facts nil)))))

(deftest availability-without-a-rule
  (testing "no :enabled-when: permit"
    (destructuring-bind (effect reason decision)
        (availability 'search-items nil)
      (declare (ignore reason))
      (ok (eq :permit effect))
      (ok (null decision)))
    (ok (eq :permit (command-availability 'tag-item (item-context "read-only")))))
  (testing "no :enabled-when, destructive: ask, with a fixed reason"
    (ensure-command 'scratch-a :arguments '() :effect :destructive)
    (destructuring-bind (effect reason decision)
        (availability 'scratch-a nil)
      (ok (eq :ask effect))
      (ok (stringp reason))
      (ok (null decision))
      (ok (equal reason (second (availability 'scratch-a (item-context "edit"))))))))

(deftest availability-three-values
  (destructuring-bind (effect reason decision)
      (availability 'rename-item (item-context "edit"))
    (ok (eq :permit effect))
    (ok (null reason) "the deciding rule has no feedback")
    (ok (typep decision 'policy-protocol:decision))
    (ok (eq :permit (policy-protocol:decision-effect decision))))
  (destructuring-bind (effect reason decision)
      (availability 'rename-item (item-context "read-only"))
    (ok (eq :forbid effect))
    (ok (equal "The list is read-only" reason))
    (ok (typep decision 'policy-protocol:decision))
    (ok (eq :forbid (policy-protocol:decision-effect decision)))
    (ok (equal "The list is read-only" (policy-protocol:decision-feedback decision))))
  (destructuring-bind (effect reason decision)
      (availability 'delete-item (item-context "edit"))
    (ok (eq :ask effect))
    (ok (equal "Deleting cannot be undone" reason))
    (ok (eq :ask (policy-protocol:decision-effect decision)))))

(deftest-parametrize availability-of-the-fixtures
    ((designator mode selected effect reason)
     ('rename-item "edit" 1 :permit nil)
     ('rename-item "edit" 0 :permit nil)
     ('rename-item "read-only" 1 :forbid "The list is read-only")
     ('move-item "edit" 1 :permit nil)
     ('move-item "read-only" 0 :forbid "The list is read-only")
     ('delete-item "edit" 1 :ask "Deleting cannot be undone")
     ('delete-item "view" 3 :ask "Deleting cannot be undone")
     ('delete-item "edit" 0 :forbid "Select an item first")
     ('delete-item "read-only" 1 :forbid "The list is read-only")
     ('(rename-item :item 42) "read-only" 1 :forbid "The list is read-only")
     ('(rename-item :item 42 :name "Draft") "edit" 1 :permit nil)
     ('(delete-item :item 42) "edit" 1 :ask "Deleting cannot be undone")
     ('(delete-item) "edit" 0 :forbid "Select an item first"))
  (destructuring-bind (got-effect got-reason decision)
      (availability designator (item-context mode :selected selected))
    (ok (eq effect got-effect))
    (ok (equal reason got-reason))
    (ok (typep decision 'policy-protocol:decision))))

(deftest availability-no-rule-decides
  (testing "permit; the policy was asked, so there is a decision"
    (destructuring-bind (effect reason decision)
        (availability 'rename-item (item-context "view"))
      (declare (ignore reason))
      (ok (eq :permit effect))
      (ok (typep decision 'policy-protocol:decision))))
  (testing "the NIL context: no facts"
    (ok (eq :permit (command-availability 'rename-item nil)))
    (ok (eq :forbid (command-availability 'delete-item nil))))
  (testing "destructive: ask, with the fixed reason"
    (ensure-command 'scratch-a :arguments '() :effect :destructive)
    (ensure-command 'scratch-b :arguments '() :effect :destructive
                               :enabled-when '(policy quiet-rules))
    (destructuring-bind (effect reason decision)
        (availability 'scratch-b (item-context "edit"))
      (ok (eq :ask effect))
      (ok (stringp reason))
      (ok (equal reason (second (availability 'scratch-a nil))))
      (ok (typep decision 'policy-protocol:decision)))
    (testing "a rule that decides wins"
      (destructuring-bind (effect reason decision)
          (availability 'scratch-b (item-context "frozen"))
        (declare (ignore decision))
        (ok (eq :forbid effect))
        (ok (equal "The list is frozen" reason)))))
  (testing "a policy that permits a destructive command wins over the default"
    (ensure-command 'scratch-c :arguments '() :effect :destructive
                               :enabled-when '(policy permissive-rules))
    (destructuring-bind (effect reason decision)
        (availability 'scratch-c nil)
      (ok (eq :permit effect))
      (ok (null reason))
      (ok (eq :permit (policy-protocol:decision-effect decision))))))

(deftest availability-own-context-object
  (ok (eq :permit (command-availability 'rename-item (make-instance 'list-view :mode "edit"))))
  (destructuring-bind (effect reason decision)
      (availability 'rename-item (make-instance 'list-view :mode "read-only"))
    (declare (ignore decision))
    (ok (eq :forbid effect))
    (ok (equal "The list is read-only" reason)))
  (ok (eq :ask (command-availability '(delete-item :item 1)
                                     (make-instance 'list-view :mode "edit")))))

(defun probe-reason (invocation &optional context)
  "Effect and reason of INVOCATION as a list."
  (subseq (availability invocation context) 0 2))

(deftest availability-request-arguments
  (define-command scratch-probe
      ((item integer)
       (name string)
       (scope (member :all :done))
       extra)
    (:groups scratch-g1)
    (:enabled-when (policy fact-rules)))
  (ok (equal '(:permit nil) (probe-reason '(scratch-probe))))
  (ok (equal '(:permit nil) (probe-reason 'scratch-probe)))
  (testing "a string value"
    (ok (equal '(:forbid "That name is taken") (probe-reason '(scratch-probe :name "secret"))))
    (ok (equal '(:permit nil) (probe-reason '(scratch-probe :name "public")))))
  (testing "a real value"
    (ok (equal '(:forbid "Item 13 is locked") (probe-reason '(scratch-probe :item 13))))
    (ok (equal '(:permit nil) (probe-reason '(scratch-probe :item 12)))))
  (testing "a keyword counts as its lower-case name"
    (ok (equal '(:forbid "Done items do not change")
               (probe-reason '(scratch-probe :scope :done))))
    (ok (equal '(:permit nil) (probe-reason '(scratch-probe :scope :all)))))
  (testing "other values are no fact"
    (ok (equal '(:permit nil) (probe-reason '(scratch-probe :extra ("name" "secret")))))
    (ok (equal '(:permit nil) (probe-reason '(scratch-probe :extra #(13))))))
  (testing "one fact per supplied argument"
    (ok (equal '(:forbid "Item 13 is locked")
               (probe-reason '(scratch-probe :name "public" :item 13 :scope :all))))))

(deftest availability-request-action-effect-groups-and-facts
  (testing "the consumer's facts"
    (ensure-command 'scratch-a :arguments '() :enabled-when '(policy fact-rules))
    (ok (equal '(:permit nil) (probe-reason 'scratch-a)))
    (ok (equal '(:permit nil)
               (probe-reason 'scratch-a (make-command-context :facts '((busy "no"))))))
    (ok (equal '(:forbid "Busy")
               (probe-reason 'scratch-a (make-command-context :facts '((busy "yes")))))))
  (testing "one group fact per group of the command"
    (ensure-command 'scratch-b :arguments '() :groups '(scratch-g1 scratch-frozen)
                               :enabled-when '(policy fact-rules))
    (ok (equal '(:forbid "This group is frozen") (probe-reason 'scratch-b)))
    (ensure-command 'scratch-b :arguments '() :groups '(scratch-g1)
                               :enabled-when '(policy fact-rules))
    (ok (equal '(:permit nil) (probe-reason 'scratch-b))))
  (testing "the action is the external name, the effect is a fact"
    (ensure-command 'scratch-c :arguments '() :effect :read
                               :external-name "scratch-reader-one"
                               :enabled-when '(policy fact-rules))
    (ok (equal '(:forbid "Reading is off") (probe-reason 'scratch-c)))
    (testing "another effect"
      (ensure-command 'scratch-c :arguments '() :effect :write
                                 :external-name "scratch-reader-one"
                                 :enabled-when '(policy fact-rules))
      (ok (equal '(:permit nil) (probe-reason 'scratch-c))))
    (testing "another external name"
      (ensure-command 'scratch-c :arguments '() :effect :read
                                 :enabled-when '(policy fact-rules))
      (ok (equal '(:permit nil) (probe-reason 'scratch-c))))))

(deftest availability-policy-looked-up-at-each-call
  (ensure-command 'scratch-a :arguments '() :enabled-when '(policy flip-rules))
  (unwind-protect
       (progn
         (ok (equal '(:permit nil) (probe-reason 'scratch-a)))
         (eval '(defpolicy flip-rules ()
                 (forbid :id "off" :feedback "Switched off")))
         (ok (equal '(:forbid "Switched off") (probe-reason 'scratch-a))))
    (eval '(defpolicy flip-rules ()
            (permit :id "on"))))
  (ok (equal '(:permit nil) (probe-reason 'scratch-a))))

(deftest availability-policy-conditions-pass-through
  (testing "a policy that does not exist can be named"
    (ok (typep (ensure-command 'scratch-a :arguments '()
                                          :enabled-when '(policy scratch-no-such-policy))
               'command)))
  (ok (signals (command-availability 'scratch-a nil) 'policy-protocol:policy-error)))

(deftest availability-unknown-command
  (ok (signals (command-availability 'scratch-a nil) 'unknown-command))
  (ok (signals (command-availability '(scratch-a :item 1) nil) 'unknown-command)))

(deftest availability-explanation
  (let ((context (item-context "read-only")))
    (multiple-value-bind (effect reason decision)
        (command-availability 'rename-item context)
      (declare (ignore effect reason))
      (let ((text (explain-availability 'rename-item context)))
        (ok (stringp text))
        (testing "it is policy-protocol's explanation of the decision"
          (ok (equal (policy-protocol:policy-explain decision nil) text)))
        (ok (search "read-only" text))
        (ok (search "The list is read-only" text))
        (testing "written to the stream when given"
          (let* ((returned nil)
                 (written (with-output-to-string (stream)
                            (setf returned
                                  (explain-availability 'rename-item context stream)))))
            (ok (equal text written))
            (ok (equal text returned))))
        (testing "for an invocation"
          (ok (equal text (explain-availability '(rename-item :item 42) context)))))))
  (testing "a permit and an ask are explained too"
    (ok (search "editing" (explain-availability 'rename-item (item-context "edit"))))
    (ok (search "confirm-delete"
                (explain-availability 'delete-item (item-context "edit"))))))

(deftest availability-available-commands
  (let ((editing (item-context "edit"))
        (nothing-selected (item-context "edit" :selected 0))
        (read-only (item-context "read-only")))
    (testing "the commands of a group, in group-commands order; ask stays in"
      (ok (equal '(rename-item delete-item move-item)
                 (command-names (available-commands editing :groups '(edit))))))
    (testing "they are command objects"
      (ok (eq (find-command 'rename-item)
              (first (available-commands editing :groups '(edit))))))
    (testing "without the forbidden ones"
      (ok (equal '(rename-item move-item)
                 (command-names (available-commands nothing-selected :groups '(edit)))))
      (ok (null (available-commands read-only :groups '(edit))))
      (ok (null (available-commands nothing-selected :groups '(danger)))))
    (testing "group by group, each command once"
      (ok (equal '(search-items count-items rename-item delete-item move-item)
                 (command-names (available-commands editing :groups '(browse edit)))))
      (ok (equal '(delete-item rename-item move-item)
                 (command-names (available-commands editing :groups '(danger edit)))))
      (ok (equal '(rename-item delete-item move-item)
                 (command-names (available-commands editing :groups '(edit danger))))))
    (testing "included groups"
      (ok (equal '(delete-item tag-item search-items count-items rename-item move-item)
                 (command-names (available-commands editing :groups '(everything)))))
      (ok (equal '(tag-item search-items count-items)
                 (command-names (available-commands read-only :groups '(everything))))))
    (testing ":effect keeps one effect class"
      (ok (equal '(search-items count-items)
                 (command-names
                  (available-commands editing :groups '(everything) :effect :read))))
      (ok (equal '(delete-item)
                 (command-names
                  (available-commands editing :groups '(everything) :effect :destructive))))
      (ok (equal '(tag-item rename-item move-item)
                 (command-names
                  (available-commands editing :groups '(everything) :effect :write)))))))

(deftest availability-available-commands-groups-in-force
  (testing "the context's groups"
    (ok (equal '(search-items count-items)
               (command-names (available-commands (item-context "edit" :groups '(browse))))))
    (ok (equal '(rename-item delete-item move-item)
               (command-names
                (available-commands (make-instance 'list-view :mode "edit" :groups '(edit)))))))
  (testing ":groups wins over the context's groups"
    (ok (equal '(delete-item)
               (command-names (available-commands (item-context "edit" :groups '(browse))
                                                  :groups '(danger))))))
  (testing "no groups in force: every command"
    (ok (same-set-p *fixture-commands*
                    (fixture-names (available-commands (item-context "edit")))))
    (ok (same-set-p '(search-items count-items tag-item)
                    (fixture-names (available-commands (item-context "read-only")))))
    (ensure-command 'scratch-a :arguments '())
    (ok (member 'scratch-a (command-names (available-commands (item-context "edit"))))))
  (testing "the NIL context: no facts, every group"
    (ok (same-set-p '(rename-item move-item search-items count-items tag-item)
                    (fixture-names (available-commands nil))))
    (ok (same-set-p '(search-items count-items)
                    (fixture-names (available-commands nil :effect :read))))))

(deftest availability-command-dependencies
  (testing "the relations the policy's conditions read: lower case, sorted, each once"
    (ok (equal '("effect" "mode" "selected-count")
               (command-dependencies (find-command 'rename-item))))
    (ok (equal '("effect" "mode" "selected-count")
               (command-dependencies (find-command 'delete-item)))))
  (testing "no policy: none"
    (ok (null (command-dependencies (find-command 'search-items)))))
  (testing "a policy with no conditions: none"
    (ok (null (command-dependencies
               (ensure-command 'scratch-a :arguments '()
                                          :enabled-when '(policy permissive-rules))))))
  (testing "another policy"
    (ok (equal '("mode")
               (command-dependencies
                (ensure-command 'scratch-b :arguments '()
                                           :enabled-when '(policy quiet-rules)))))
    (ok (equal '("argument" "busy" "effect" "group")
               (command-dependencies
                (ensure-command 'scratch-c :arguments '()
                                           :enabled-when '(policy fact-rules)))))))
