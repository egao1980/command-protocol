(in-package #:command-protocol/tests)

;;;; run-command: the five steps in order, each condition and each restart,
;;;; defaults reach the function.

(deftest run-calls-the-function
  (let ((*calls* '())
        (context (item-context "edit")))
    (ok (equal '(:renamed 42 "Draft")
               (run-command '(rename-item :item 42 :name "Draft") context)))
    (ok (equal '((rename-item 42 "Draft")) *calls*) "called once")
    (testing "the function's values; the context is its first argument"
      (let ((values (multiple-value-list
                     (run-command '(rename-item :name "Draft" :item 42) context))))
        (ok (= 2 (length values)))
        (ok (equal '(:renamed 42 "Draft") (first values)))
        (ok (eq context (second values)))))
    (testing "a context object of the consumer's"
      (let ((view (make-instance 'list-view :mode "edit")))
        (ok (eq view (nth-value 1 (run-command '(rename-item :item 1 :name "a") view))))))))

(deftest run-with-the-nil-context
  (let ((*calls* '()))
    (ok (equal '(:tagged 1 "urgent" t "soon")
               (run-command '(tag-item :item 1 :tag "urgent" :pinned t :note "soon") nil)))
    (ok (null (nth-value 1 (run-command '(rename-item :item 1 :name "a") nil))))
    (ok (= 2 (length *calls*)))))

(deftest run-defaults-reach-the-function
  (let ((*calls* '()))
    (testing "a default is passed, an optional argument with none is not"
      (ok (equal '(:search "milk" :all :unset)
                 (run-command '(search-items :query "milk") nil)))
      (ok (equal '(:search "milk" :done 5)
                 (run-command '(search-items :limit 5 :scope :done :query "milk") nil))))
    (testing "the arguments are keywords"
      (ok (plist-equal '(:type :open) (run-command '(count-items) nil)))
      (ok (plist-equal '(:type :open :count 3) (run-command '(count-items :count 3) nil)))
      (ok (plist-equal '(:type :done :count 3)
                       (run-command '(count-items :count 3 :type :done) nil))))))

(deftest run-coerce
  (let ((*calls* '())
        (context (item-context "edit")))
    (ok (equal '(:renamed 42 "Draft")
               (run-command '(rename-item :item "42" :name "Draft") context :coerce t)))
    (ok (equal '(:search "milk" :open 5)
               (run-command '(search-items :query "milk" :scope "open" :limit "5") nil
                            :coerce t)))
    (ok (signals (run-command '(rename-item :item "42" :name "Draft") context)
            'invalid-argument))
    (ok (= 2 (length *calls*)))))

(deftest-parametrize run-steps-in-order
    ((invocation mode expected)
     :ids ("unknown-command" "unknown-argument-before-incomplete"
           "invalid-argument-before-incomplete" "incomplete-before-unavailable"
           "incomplete-before-not-runnable" "unavailable-before-not-runnable"
           "unavailable" "needs-approval" "not-runnable")
     ('(scratch-a :item 1) "read-only" 'unknown-command)
     ('(rename-item :colour "red") "read-only" 'unknown-argument)
     ('(rename-item :item "x") "read-only" 'invalid-argument)
     ('(rename-item :item 1) "read-only" 'command-incomplete)
     ('(move-item :item 1) "edit" 'command-incomplete)
     ('(move-item :item 1 :position 2) "read-only" 'command-unavailable)
     ('(rename-item :item 1 :name "Draft") "read-only" 'command-unavailable)
     ('(delete-item :item 1) "edit" 'command-needs-approval)
     ('(move-item :item 1 :position 2) "edit" 'command-not-runnable))
  (let ((*calls* '()))
    (let ((condition (signalled (run-command invocation (item-context mode)))))
      (ok (typep condition expected))
      (ok (typep condition 'command-error)))
    (ok (null *calls*) "the function is not called")))

(deftest run-validation-restarts
  (let ((*calls* '())
        (context (item-context "edit")))
    (testing "use-value for an unknown command"
      (ok (equal '(:renamed 1 "Draft")
                 (invoking (unknown-command use-value 'rename-item)
                   (run-command '(scratch-a :item 1 :name "Draft") context)))))
    (testing "skip-argument"
      (ok (equal '(:renamed 1 "Draft")
                 (invoking (unknown-argument skip-argument)
                   (run-command '(rename-item :item 1 :colour "red" :name "Draft") context)))))
    (testing "use-value for an invalid argument"
      (ok (equal '(:renamed 42 "Draft")
                 (invoking (invalid-argument use-value 42)
                   (run-command '(rename-item :item "x" :name "Draft") context)))))
    (ok (= 3 (length *calls*)))
    (testing "drop-argument leaves it pending: the run is incomplete"
      (ok (typep (signalled
                   (invoking (invalid-argument drop-argument)
                     (run-command '(rename-item :item "x" :name "Draft") context)))
                 'command-incomplete))
      (ok (= 3 (length *calls*))))))

(deftest run-incomplete
  (let ((*calls* '())
        (context (item-context "edit")))
    (ok (signals (run-command '(rename-item :item 1) context) 'command-incomplete))
    (let ((condition (signalled (run-command '(rename-item :item 1) context))))
      (ok (equal '(rename-item :item 1) (command-error-invocation condition)))
      (ok (equal '(:name) (argument-keys (command-error-missing condition)))))
    (let ((condition (signalled (run-command '(rename-item) context))))
      (ok (equal '(rename-item) (command-error-invocation condition)))
      (ok (equal '(:item :name) (argument-keys (command-error-missing condition)))))
    (testing "optional arguments are not missing"
      (ok (equal '(:query)
                 (argument-keys
                  (command-error-missing (signalled (run-command '(search-items) nil)))))))
    (ok (null *calls*))
    (testing "supply-arguments: a plist, then the run goes on"
      (ok (equal '(:renamed 1 "Draft")
                 (invoking (command-incomplete supply-arguments '(:name "Draft"))
                   (run-command '(rename-item :item 1) context))))
      (ok (equal '(:renamed 2 "Final")
                 (invoking (command-incomplete supply-arguments '(:name "Final" :item 2))
                   (run-command '(rename-item) context))))
      (ok (equal '((rename-item 2 "Final") (rename-item 1 "Draft")) *calls*)))
    (testing "the next steps still apply"
      (ok (typep (signalled
                   (invoking (command-incomplete supply-arguments '(:name "Draft"))
                     (run-command '(rename-item :item 1) (item-context "read-only"))))
                 'command-unavailable))
      (ok (typep (signalled
                   (invoking (command-incomplete supply-arguments '(:position 2))
                     (run-command '(move-item :item 1) context)))
                 'command-not-runnable))
      (ok (= 2 (length *calls*))))))

(deftest run-unavailable
  (let ((*calls* '())
        (context (item-context "read-only")))
    (ok (signals (run-command '(rename-item :item 1 :name "Draft") context)
            'command-unavailable))
    (let ((condition (signalled (run-command '(rename-item :name "Draft" :item 1) context))))
      (ok (equal '(rename-item :item 1 :name "Draft") (command-error-invocation condition)))
      (ok (equal "The list is read-only" (command-error-reason condition)))
      (ok (typep (command-error-decision condition) 'policy-protocol:decision))
      (ok (eq :forbid (policy-protocol:decision-effect (command-error-decision condition)))))
    (let ((condition (signalled (run-command '(delete-item :item 1)
                                             (item-context "edit" :selected 0)))))
      (ok (typep condition 'command-unavailable))
      (ok (equal "Select an item first" (command-error-reason condition))))
    (ok (null *calls*))))

(deftest run-needs-approval
  (let ((*calls* '())
        (context (item-context "edit")))
    (ok (signals (run-command '(delete-item :item 7) context) 'command-needs-approval))
    (let ((condition (signalled (run-command '(delete-item :item 7) context))))
      (ok (equal '(delete-item :item 7) (command-error-invocation condition)))
      (ok (equal "Deleting cannot be undone" (command-error-reason condition)))
      (ok (typep (command-error-decision condition) 'policy-protocol:decision))
      (ok (eq :ask (policy-protocol:decision-effect (command-error-decision condition)))))
    (ok (null *calls*))
    (testing "deny signals command-unavailable"
      (let ((condition (signalled
                         (invoking (command-needs-approval deny)
                           (run-command '(delete-item :item 7) context)))))
        (ok (typep condition 'command-unavailable))
        (ok (not (typep condition 'command-needs-approval))))
      (ok (null *calls*)))
    (testing "approve runs it"
      (ok (equal '(:deleted 7)
                 (invoking (command-needs-approval approve)
                   (run-command '(delete-item :item 7) context))))
      (ok (equal '((delete-item 7)) *calls*)))))

(deftest run-needs-approval-by-the-destructive-default
  (let ((*calls* '()))
    (ensure-command 'scratch-a :arguments '((item integer)) :effect :destructive
                               :function 'delete-item!)
    (let ((condition (signalled (run-command '(scratch-a :item 3) nil))))
      (ok (typep condition 'command-needs-approval))
      (ok (equal '(scratch-a :item 3) (command-error-invocation condition)))
      (ok (stringp (command-error-reason condition)))
      (ok (null (command-error-decision condition)) "no policy was asked"))
    (ok (equal '(:deleted 3)
               (invoking (command-needs-approval approve)
                 (run-command '(scratch-a :item 3) nil))))
    (testing "approval comes before the missing function"
      (ensure-command 'scratch-b :arguments '() :effect :destructive)
      (ok (typep (signalled (run-command '(scratch-b) nil)) 'command-needs-approval))
      (ok (typep (signalled
                   (invoking (command-needs-approval approve)
                     (run-command '(scratch-b) nil)))
                 'command-not-runnable)))
    (ok (= 1 (length *calls*)))))

(deftest run-not-runnable
  (let ((context (item-context "edit")))
    (ok (signals (run-command '(move-item :item 1 :position 2) context)
            'command-not-runnable))
    (ok (same-command-p
         (command-error-command
          (signalled (run-command '(move-item :item 1 :position 2) context)))
         'move-item))
    (testing "use-value: a function to call"
      (let ((seen nil))
        (ok (equal '(:moved 1 2)
                   (invoking (command-not-runnable
                              use-value
                              (lambda (context &key item position)
                                (setf seen context)
                                (list :moved item position)))
                     (run-command '(move-item :position 2 :item 1) context))))
        (ok (eq context seen))))))
