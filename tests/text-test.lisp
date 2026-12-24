(in-package #:command-protocol/tests)

;;;; The text form: parse-invocation, unparse-invocation, the round trip.

(deftest text-examples-of-the-brief
  (ok (equal '(rename-item :item 42 :name "Draft")
             (parse-invocation "rename-item 42 \"Draft\"")))
  (ok (equal '(rename-item :name "Draft")
             (parse-invocation "rename-item :name \"Draft\"")))
  (ok (equal "rename-item :item 42 :name \"Draft\""
             (unparse-invocation '(rename-item :name "Draft" :item 42)))))

(deftest-parametrize text-parse
    ((text expected)
     :ids ("positional" "named" "named-any-order" "mixed" "pending-positional"
           "pending-named" "no-arguments" "parenthesised" "parenthesised-named"
           "parenthesised-pending" "upper-case-name" "mixed-case-name" "spaces"
           "external-name" "external-name-upper-case" "bare-word" "bare-word-case"
           "bare-word-member" "keyword-value" "bare-word-after-key" "all-positional"
           "string-to-integer" "cl-names-positional" "cl-names-named" "default-not-added"
           "true" "false-and-type-t" "type-t-number" "negative" "zero")
     ("rename-item 42 \"Draft\"" '(rename-item :item 42 :name "Draft"))
     ("rename-item :item 42 :name \"Draft\"" '(rename-item :item 42 :name "Draft"))
     ("rename-item :name \"Draft\" :item 42" '(rename-item :item 42 :name "Draft"))
     ("rename-item 42 :name \"Draft\"" '(rename-item :item 42 :name "Draft"))
     ("rename-item 42" '(rename-item :item 42))
     ("rename-item :name \"Draft\"" '(rename-item :name "Draft"))
     ("rename-item" '(rename-item))
     ("(rename-item 42 \"Draft\")" '(rename-item :item 42 :name "Draft"))
     ("(rename-item 42 :name \"Draft\")" '(rename-item :item 42 :name "Draft"))
     ("(rename-item)" '(rename-item))
     ("RENAME-ITEM 42 \"Draft\"" '(rename-item :item 42 :name "Draft"))
     ("Rename-Item 42" '(rename-item :item 42))
     ("  rename-item   42   \"Draft\"  " '(rename-item :item 42 :name "Draft"))
     ("search \"milk\"" '(search-items :query "milk"))
     ("SEARCH \"milk\"" '(search-items :query "milk"))
     ("search milk" '(search-items :query "milk"))
     ("rename-item 42 Draft" '(rename-item :item 42 :name "draft"))
     ("search milk open" '(search-items :query "milk" :scope :open))
     ("search milk :scope :done :limit 5" '(search-items :query "milk" :scope :done :limit 5))
     ("search :scope done :query milk" '(search-items :query "milk" :scope :done))
     ("search \"milk and honey\" done 5"
      '(search-items :query "milk and honey" :scope :done :limit 5))
     ("search milk :limit \"5\"" '(search-items :query "milk" :limit 5))
     ("count-items done 3" '(count-items :type :done :count 3))
     ("count-items :count 3 :type open" '(count-items :type :open :count 3))
     ("count-items" '(count-items))
     ("tag-item 1 urgent t" '(tag-item :item 1 :tag "urgent" :pinned t))
     ("tag-item 1 urgent nil hello" '(tag-item :item 1 :tag "urgent" :pinned nil :note "hello"))
     ("tag-item 1 \"to do\" :note 42" '(tag-item :item 1 :tag "to do" :note 42))
     ("delete-item -7" '(delete-item :item -7))
     ("move-item 3 0" '(move-item :item 3 :position 0)))
  (ok (equal expected (parse-invocation text))))

(deftest-parametrize text-parse-error
    ((text)
     :ids ("empty" "blank" "open-string" "open-parenthesis" "close-parenthesis"
           "read-time-evaluation" "too-many-positional" "too-many-positional-for-one"
           "too-many-after-optional" "keyword-without-value"
           "keyword-without-value-after-positional")
     ("")
     ("   ")
     ("rename-item 42 \"Draft")
     ("(rename-item 42 \"Draft\"")
     ("rename-item 42)")
     ("rename-item #.(+ 40 2)")
     ("rename-item 42 \"Draft\" 7")
     ("delete-item 1 2")
     ("search milk open 5 6")
     ("rename-item :name")
     ("rename-item 42 :name"))
  (ok (signals (parse-invocation text) 'invocation-parse-error))
  (let ((condition (signalled (parse-invocation text))))
    (ok (typep condition 'command-error))
    (ok (equal text (command-error-text condition)))
    (ok (command-error-reason condition))))

(deftest-parametrize text-parse-validates
    ((text expected)
     :ids ("unknown-command" "symbol-name-is-not-the-external-name" "unknown-argument"
           "cannot-be-coerced" "min-length" "member" "minimum")
     ("frobnicate 1" 'unknown-command)
     ("search-items milk" 'unknown-command)
     ("rename-item :colour red" 'unknown-argument)
     ("rename-item abc" 'invalid-argument)
     ("rename-item 42 \"\"" 'invalid-argument)
     ("search milk closed" 'invalid-argument)
     ("move-item 3 -1" 'invalid-argument))
  (let ((condition (signalled (parse-invocation text))))
    (ok (typep condition expected))
    (ok (not (typep condition 'invocation-parse-error)))))

(deftest-parametrize text-unparse
    ((invocation expected)
     :ids ("declaration-order" "pending" "no-arguments" "external-name" "spaces"
           "negative" "zero" "true" "nil" "false" "quote" "backslash" "number-like-string")
     ('(rename-item :name "Draft" :item 42) "rename-item :item 42 :name \"Draft\"")
     ('(rename-item :name "Draft") "rename-item :name \"Draft\"")
     ('(rename-item) "rename-item")
     ('(search-items :query "milk") "search :query \"milk\"")
     ('(search-items :limit 5 :query "milk and honey")
      "search :query \"milk and honey\" :limit 5")
     ('(delete-item :item -7) "delete-item :item -7")
     ('(move-item :position 0 :item 3) "move-item :item 3 :position 0")
     ('(tag-item :pinned t :item 1) "tag-item :item 1 :pinned t")
     ('(tag-item :note nil) "tag-item :note nil")
     ('(tag-item :pinned nil :item 1) "tag-item :item 1 :pinned nil")
     ('(rename-item :name "say \"hi\"") "rename-item :name \"say \\\"hi\\\"\"")
     ('(rename-item :name "a\\b") "rename-item :name \"a\\\\b\"")
     ('(rename-item :name "42") "rename-item :name \"42\""))
  (ok (equal expected (unparse-invocation invocation))))

(deftest text-unparse-keyword-value
  (testing "a keyword is printed as its lower-case name"
    (ok (member (unparse-invocation '(count-items :count 3 :type :done))
                '("count-items :type done :count 3" "count-items :type :done :count 3")
                :test #'equal))
    (ok (equal '(search-items :scope :open)
               (parse-invocation (unparse-invocation '(search-items :scope :open)))))))

(deftest text-unparse-unknown-command
  (ok (signals (unparse-invocation '(scratch-a :item 1)) 'unknown-command)))

(deftest text-unprintable-argument
  (ok (signals (unparse-invocation '(tag-item :note (1 2))) 'unprintable-argument))
  (ok (signals (unparse-invocation (list 'tag-item :note (vector 1 2)))
          'unprintable-argument))
  (ok (signals (unparse-invocation (list 'tag-item :item 1 :note (find-command 'tag-item)))
          'unprintable-argument))
  (let ((condition (signalled (unparse-invocation '(tag-item :item 1 :note (1 2))))))
    (ok (typep condition 'command-error))
    (ok (same-command-p (command-error-command condition) 'tag-item))
    (ok (eq :note (argument-key (command-error-argument condition))))
    (ok (equal '(1 2) (command-error-value condition))))
  (testing "use-value: the text to print for it"
    (ok (equal "tag-item :note <list>"
               (invoking (unprintable-argument use-value "<list>")
                 (unparse-invocation '(tag-item :note (1 2))))))
    (ok (equal "tag-item :item 1 :tag \"urgent\" :note \"(1 2)\""
               (invoking (unprintable-argument use-value "\"(1 2)\"")
                 (unparse-invocation '(tag-item :note (1 2) :tag "urgent" :item 1)))))))

(defparameter *round-trip-invocations*
  '(((rename-item :item 42 :name "Draft"))
    ((rename-item :name "Draft" :item 42))
    ((rename-item :name "Draft"))
    ((rename-item :item 42))
    ((rename-item))
    ((rename-item :name "say \"hi\" and a \\ too"))
    ((rename-item :name "42"))
    ((rename-item :name "nil"))
    ((rename-item :name ":keyword (looking) #thing; 'x"))
    ((rename-item :name "Mixed Case"))
    ((delete-item :item -7))
    ((delete-item))
    ((move-item :position 0 :item 3))
    ((search-items :query "milk and honey" :scope :done :limit 5))
    ((search-items :scope :open))
    ((search-items :query "milk"))
    ((count-items :count 3 :type :done))
    ((count-items))
    ((tag-item :item 1 :tag "urgent" :pinned t :note "see #12"))
    ((tag-item :pinned nil))
    ((tag-item :note 42))
    ((tag-item :note nil))
    ((tag-item :note t)))
  "Invocations whose values have a text form, complete and pending.")

(deftest-parametrize text-round-trip
    ((invocation) :rows *round-trip-invocations*)
  (let ((text (unparse-invocation invocation)))
    (ok (stringp text))
    (ok (equal (validate-invocation invocation) (parse-invocation text)))
    (testing "the text is stable"
      (ok (equal text (unparse-invocation (parse-invocation text)))))))
