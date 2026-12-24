(in-package #:command-protocol/tests)

;;;; Invocations: (name . plist), validation and coercion, pending arguments,
;;;; the conditions of validate-invocation and their restarts.

(deftest invocation-is-a-list
  (ok (equal '(rename-item :item 42 :name "Draft")
             (make-invocation 'rename-item :item 42 :name "Draft")))
  (ok (equal '(rename-item :item 42) (make-invocation 'rename-item :item 42)))
  (ok (equal '(rename-item) (make-invocation 'rename-item)))
  (testing "the command must exist"
    (ok (signals (make-invocation 'scratch-a :item 42) 'unknown-command)))
  (testing "readers"
    (let ((invocation (make-invocation 'rename-item :item 42 :name "Draft")))
      (ok (eq 'rename-item (invocation-name invocation)))
      (ok (eq (find-command 'rename-item) (invocation-command invocation)))
      (ok (equal '(:item 42 :name "Draft") (invocation-arguments invocation))))
    (ok (eq 'search-items (invocation-name '(search-items :query "milk"))))
    (ok (eq (find-command 'search-items)
            (invocation-command '(search-items :query "milk"))))
    (ok (equal '(:query "milk") (invocation-arguments '(search-items :query "milk"))))
    (ok (null (invocation-arguments '(search-items))))))

(deftest-parametrize invocation-validate
    ((invocation coerce expected)
     :ids ("complete" "declaration-order" "pending" "empty" "defaults-not-added"
           "optional" "keyword" "type-t" "false" "coerce-integer" "coerce-member"
           "coerce-leaves-values-that-fit" "coerce-pending")
     ('(rename-item :item 42 :name "Draft") nil '(rename-item :item 42 :name "Draft"))
     ('(rename-item :name "Draft" :item 42) nil '(rename-item :item 42 :name "Draft"))
     ('(rename-item :name "Draft") nil '(rename-item :name "Draft"))
     ('(rename-item) nil '(rename-item))
     ('(search-items :query "milk") nil '(search-items :query "milk"))
     ('(search-items :limit 5 :query "milk") nil '(search-items :query "milk" :limit 5))
     ('(count-items :count 3 :type :done) nil '(count-items :type :done :count 3))
     ('(tag-item :note (1 2) :item 1) nil '(tag-item :item 1 :note (1 2)))
     ('(tag-item :pinned nil :item 1) nil '(tag-item :item 1 :pinned nil))
     ('(rename-item :item "42") t '(rename-item :item 42))
     ('(search-items :scope "open" :query "milk" :limit "5") t
      '(search-items :query "milk" :scope :open :limit 5))
     ('(rename-item :name "Draft" :item 42) t '(rename-item :item 42 :name "Draft"))
     ('(move-item :position "0") t '(move-item :position 0)))
  (ok (equal expected (validate-invocation invocation :coerce coerce))))

(deftest invocation-validate-leaves-its-input
  (let* ((invocation (list 'rename-item :name "Draft" :item "42"))
         (copy (copy-tree invocation)))
    (ok (equal '(rename-item :item 42 :name "Draft")
               (validate-invocation invocation :coerce t)))
    (ok (equal copy invocation))))

(deftest invocation-unknown-command
  (ok (signals (validate-invocation '(scratch-a :item 42)) 'unknown-command))
  (let ((condition (signalled (validate-invocation '(scratch-a :item 42)))))
    (ok (typep condition 'command-error))
    (ok (eq 'scratch-a (command-error-name condition))))
  (testing "use-value: another name"
    (ok (equal '(rename-item :item 42)
               (invoking (unknown-command use-value 'rename-item)
                 (validate-invocation '(scratch-a :item 42))))))
  (testing "use-value: a command"
    (ok (equal '(rename-item :item 42)
               (invoking (unknown-command use-value (find-command 'rename-item))
                 (validate-invocation '(scratch-a :item 42)))))))

(deftest invocation-unknown-argument
  (ok (signals (validate-invocation '(rename-item :item 42 :colour "red"))
          'unknown-argument))
  (let ((condition (signalled (validate-invocation '(rename-item :item 42 :colour "red")))))
    (ok (typep condition 'command-error))
    (ok (same-command-p (command-error-command condition) 'rename-item))
    (ok (eq :colour (command-error-name condition))))
  (testing "skip-argument goes on without that key"
    (ok (equal '(rename-item :item 42)
               (invoking (unknown-argument skip-argument)
                 (validate-invocation '(rename-item :item 42 :colour "red")))))
    (ok (equal '(rename-item :item 42 :name "Draft")
               (invoking (unknown-argument skip-argument)
                 (validate-invocation
                  '(rename-item :size 3 :name "Draft" :colour "red" :item 42)))))))

(deftest-parametrize invocation-invalid-argument
    ((invocation coerce argument value)
     :ids ("type" "min-length" "minimum" "member" "no-coercion-unless-asked"
           "cannot-be-coerced" "member-cannot-be-coerced")
     ('(rename-item :item :seven) nil :item :seven)
     ('(rename-item :item 42 :name "") nil :name "")
     ('(move-item :item 1 :position -1) nil :position -1)
     ('(search-items :query "milk" :scope :closed) nil :scope :closed)
     ('(rename-item :item "42") nil :item "42")
     ('(rename-item :item "forty-two") t :item "forty-two")
     ('(search-items :scope "closed") t :scope "closed"))
  (ok (signals (validate-invocation invocation :coerce coerce) 'invalid-argument))
  (let ((condition (signalled (validate-invocation invocation :coerce coerce))))
    (ok (typep condition 'command-error))
    (ok (same-command-p (command-error-command condition) (first invocation)))
    (ok (eq argument (argument-key (command-error-argument condition))))
    (ok (equal value (command-error-value condition)))
    (ok (typep (command-error-cause condition) 'schema-protocol:schema-issue))))

(defun invalid-arguments-seen (invocation &key coerce)
  "Validates INVOCATION, dropping every invalid argument. Returns the keys of
the arguments signalled, in the order signalled, and the result."
  (let ((seen '()))
    (let ((result (handler-bind
                      ((invalid-argument
                         (lambda (condition)
                           (push (argument-key (command-error-argument condition)) seen)
                           (invoke-restart (find-restart 'drop-argument condition)))))
                    (validate-invocation invocation :coerce coerce))))
      (values (nreverse seen) result))))

(deftest invocation-invalid-argument-once-each-in-declaration-order
  (multiple-value-bind (seen result)
      (invalid-arguments-seen '(rename-item :name "" :item "x"))
    (ok (equal '(:item :name) seen))
    (ok (equal '(rename-item) result)))
  (multiple-value-bind (seen result)
      (invalid-arguments-seen '(search-items :limit 0 :scope :closed :query "milk"))
    (ok (equal '(:scope :limit) seen))
    (ok (equal '(search-items :query "milk") result)))
  (multiple-value-bind (seen result)
      (invalid-arguments-seen '(search-items :limit "many" :scope "open" :query "")
                              :coerce t)
    (ok (equal '(:query :limit) seen))
    (ok (equal '(search-items :scope :open) result))))

(deftest invocation-invalid-argument-restarts
  (testing "use-value: another value"
    (ok (equal '(rename-item :item 7)
               (invoking (invalid-argument use-value 7)
                 (validate-invocation '(rename-item :item "x")))))
    (ok (equal '(rename-item :item 7 :name "Draft")
               (invoking (invalid-argument use-value 7)
                 (validate-invocation '(rename-item :name "Draft" :item "x"))))))
  (testing "use-value: the new value is checked again"
    (let ((values (list "still wrong" :no 7))
          (seen '()))
      (ok (equal '(rename-item :item 7)
                 (handler-bind
                     ((invalid-argument
                        (lambda (condition)
                          (push (command-error-value condition) seen)
                          (use-value (pop values) condition))))
                   (validate-invocation '(rename-item :item "x")))))
      (ok (equal '("x" "still wrong" :no) (reverse seen)))))
  (testing "drop-argument leaves it pending"
    (ok (equal '(rename-item :name "Draft")
               (invoking (invalid-argument drop-argument)
                 (validate-invocation '(rename-item :name "Draft" :item "x")))))
    (ok (equal '(:item)
               (argument-keys
                (missing-arguments
                 (invoking (invalid-argument drop-argument)
                   (validate-invocation '(rename-item :name "Draft" :item "x")))))))))

(deftest invocation-missing-arguments
  (testing "in declaration order"
    (ok (equal '(:item :name) (argument-keys (missing-arguments '(rename-item)))))
    (ok (equal '(:item) (argument-keys (missing-arguments '(rename-item :name "Draft")))))
    (ok (equal '(:name) (argument-keys (missing-arguments '(rename-item :item 42)))))
    (ok (equal '(:item :tag :note)
               (argument-keys (missing-arguments '(tag-item :pinned t))))))
  (testing "they are the argument objects"
    (ok (equal (command-arguments (find-command 'rename-item))
               (missing-arguments '(rename-item)))))
  (testing "without optional ones"
    (ok (equal '(:query) (argument-keys (missing-arguments '(search-items)))))
    (ok (null (missing-arguments '(search-items :query "milk"))))
    (ok (null (missing-arguments '(count-items)))))
  (testing "nothing is missing from a complete invocation"
    (ok (null (missing-arguments '(rename-item :item 42 :name "Draft"))))))

(deftest invocation-next-argument
  (ok (eq :item (argument-name (next-argument '(rename-item)))))
  (ok (eq :item (argument-name (next-argument '(rename-item :name "Draft")))))
  (ok (eq :name (argument-name (next-argument '(rename-item :item 42)))))
  (ok (typep (next-argument '(rename-item)) 'command-argument))
  (ok (null (next-argument '(rename-item :item 42 :name "Draft"))))
  (ok (null (next-argument '(search-items :query "milk"))))
  (ok (null (next-argument '(count-items)))))

(deftest invocation-complete-p
  (ok (complete-p '(rename-item :item 42 :name "Draft")))
  (ok (complete-p '(rename-item :name "Draft" :item 42)))
  (ok (not (complete-p '(rename-item :item 42))))
  (ok (not (complete-p '(rename-item))))
  (ok (complete-p '(search-items :query "milk")))
  (ok (complete-p '(count-items)))
  (ok (not (complete-p '(search-items :scope :open)))))

(deftest invocation-supply-argument
  (let* ((invocation (list 'rename-item :item 42))
         (copy (copy-tree invocation))
         (supplied (supply-argument invocation :name "Draft")))
    (ok (equal '(rename-item :item 42 :name "Draft") (validate-invocation supplied)))
    (ok (complete-p supplied))
    (testing "the input is not changed"
      (ok (equal copy invocation))
      (ok (not (eq supplied invocation)))))
  (testing "NAME is a keyword or a symbol"
    (ok (equal '(rename-item :item 42 :name "Draft")
               (validate-invocation (supply-argument '(rename-item :item 42) 'name "Draft"))))
    (ok (equal '(count-items :count 3)
               (validate-invocation (supply-argument '(count-items) 'count 3)))))
  (testing "in any order"
    (ok (equal '(rename-item :item 42 :name "Draft")
               (validate-invocation
                (supply-argument '(rename-item :name "Draft") :item 42)))))
  (testing "a supplied argument is replaced"
    (ok (equal '(rename-item :item 43)
               (validate-invocation (supply-argument '(rename-item :item 42) :item 43)))))
  (testing "step by step to a complete invocation"
    (let ((invocation (make-invocation 'rename-item)))
      (setf invocation (supply-argument invocation
                                        (argument-name (next-argument invocation))
                                        42))
      (ok (eq :name (argument-name (next-argument invocation))))
      (setf invocation (supply-argument invocation
                                        (argument-name (next-argument invocation))
                                        "Draft"))
      (ok (null (next-argument invocation)))
      (ok (equal '(rename-item :item 42 :name "Draft") (validate-invocation invocation)))))
  (testing "coercion"
    (ok (equal '(rename-item :item 42)
               (validate-invocation (supply-argument '(rename-item) :item "42" :coerce t))))
    (ok (equal '(search-items :scope :done)
               (validate-invocation
                (supply-argument '(search-items) :scope "done" :coerce t)))))
  (testing "the value is validated"
    (ok (signals (supply-argument '(rename-item) :item "42") 'invalid-argument))
    (ok (signals (supply-argument '(rename-item :item 42) :name "") 'invalid-argument))
    (ok (signals (supply-argument '(rename-item) :colour "red") 'unknown-argument))
    (ok (signals (supply-argument '(scratch-a) :item 42) 'unknown-command))))

(deftest-parametrize invocation-fits-argument-p
    ((command name value coerce expected)
     ('rename-item :item 42 nil t)
     ('rename-item :item "42" nil nil)
     ('rename-item :item "42" t t)
     ('rename-item :item "forty-two" t nil)
     ('rename-item :name "Draft" nil t)
     ('rename-item :name "" nil nil)
     ('rename-item :name 42 nil nil)
     ('move-item :position 0 nil t)
     ('move-item :position -1 nil nil)
     ('search-items :scope :open nil t)
     ('search-items :scope :closed nil nil)
     ('search-items :scope "open" t t)
     ('search-items :limit 1 nil t)
     ('search-items :limit 0 nil nil)
     ('count-items :count 3 nil t)
     ('count-items :type :done nil t)
     ('count-items :type 3 nil nil)
     ('tag-item :note '(1 2) nil t)
     ('tag-item :pinned t nil t)
     ('tag-item :pinned "yes" nil nil))
  (let ((fits (fits-argument-p (find-command command) name value :coerce coerce)))
    (if expected
        (ok fits)
        (ok (not fits)))))
