(in-package #:command-protocol)

;;;; The text form: an invocation printed as Lisp data without the outer
;;;; parentheses. Tokens are read by sexp-protocol's safe reader: nothing is
;;;; interned or evaluated.

(defstruct (keyword-token (:constructor make-keyword-token (name)))
  "A :NAME token of a line, kept apart from a bare word until its place in the
line says whether it is an argument key or a value."
  (name "" :type string :read-only t))

(defun read-word (name keywordp)
  "What a token that is no number, string, T or NIL reads as: a keyword token
for :NAME, the lower-case name for a bare word."
  (if keywordp
      (make-keyword-token name)
      (string-downcase name)))

(defun read-tokens (text)
  "The data of the line TEXT, read one by one with SAFE-READ-SEXP."
  (with-input-from-string (stream text)
    (loop for token = (sexp-protocol:safe-read-sexp stream
                                                    :symbols '(t nil)
                                                    :unknown-symbol #'read-word
                                                    :eof-error-p nil
                                                    :eof-value stream)
          until (eq token stream)
          collect token)))

(defun token-value (token)
  "TOKEN as an argument value: a keyword token counts as its lower-case name,
also inside a list."
  (typecase token
    (keyword-token (string-downcase (keyword-token-name token)))
    (cons (cons (token-value (car token)) (token-value (cdr token))))
    (t token)))

(defun parse-invocation (text)
  "The invocation the line TEXT stands for, validated with coercion (so a
pending line gives a pending invocation).

  (parse-invocation \"rename-item 42 \\\"Draft\\\"\") => (rename-item :item 42 :name \"Draft\")
  (parse-invocation \"rename-item :name \\\"Draft\\\"\") => (rename-item :name \"Draft\")

The first token names the command by external name, case ignored. Then come
positional values, taken in declaration order, and after the first keyword only
:name value pairs. The whole line may sit in one pair of parentheses. A bare
word is its lower-case name as a string, a keyword value likewise; strings,
numbers, T and NIL are themselves. This is not a shell syntax.

Text that cannot be read, an empty line, more positional values than arguments,
an argument given twice or a keyword with no value signals
INVOCATION-PARSE-ERROR. An unknown command, an unknown argument and a value that
does not fit signal the conditions of VALIDATE-INVOCATION, with its restarts."
  (check-type text string)
  (flet ((refuse (control &rest arguments)
           (error 'invocation-parse-error :text text
                                          :reason (apply #'format nil control arguments))))
    (let ((tokens (handler-case (read-tokens text)
                    ;; The reader's conditions belong to sexp-protocol and to
                    ;; the serdes stack under it: whatever stops the read, the
                    ;; line is not an invocation.
                    (error (condition)
                      (refuse "the text cannot be read: ~A" condition)))))
      (when (and tokens (null (rest tokens)) (consp (first tokens)))
        (setf tokens (first tokens)))
      (unless (and (listp tokens) (null (cdr (last tokens))))
        (refuse "the line is not a list of tokens"))
      (when (null tokens)
        (refuse "the line is empty"))
      (unless (stringp (first tokens))
        (refuse "the line does not start with a command name"))
      (let* ((command (find-command (first tokens)))
             (declared (command-arguments command))
             (remaining (rest tokens))
             (plist '()))
        (flet ((add (argument token)
                 (when (loop for key in plist by #'cddr
                               thereis (eq key (argument-name argument)))
                   (refuse "the argument ~(~A~) is given twice" (argument-name argument)))
                 (setf plist (append plist (list (argument-name argument)
                                                 (token-value token))))))
          ;; Positional values, in declaration order.
          (loop while (and remaining (not (keyword-token-p (first remaining))))
                do (when (null declared)
                     (refuse "more positional values than the command ~A has arguments"
                             (command-external-name command)))
                   (add (pop declared) (pop remaining)))
          ;; After the first keyword: :name value pairs only.
          (loop while remaining
                do (let ((key (pop remaining)))
                     (unless (keyword-token-p key)
                       (refuse "a positional value follows a keyword"))
                     (when (null remaining)
                       (refuse "the keyword :~(~A~) has no value" (keyword-token-name key)))
                     (let ((token (pop remaining))
                           (argument (find (keyword-token-name key) (command-arguments command)
                                           :key #'argument-name :test #'string-equal)))
                       (if argument
                           (add argument token)
                           (restart-case (error 'unknown-argument
                                                :command command
                                                :name (keyword-token-name key))
                             (skip-argument ()
                               :report "Go on without that key."
                               nil)))))))
        (validate-invocation (cons (command-name command) plist) :coerce t)))))

(defun plain-word-p (string)
  "True when STRING reads back as one bare word or keyword name."
  (and (plusp (length string))
       (every (lambda (character)
                (or (alphanumericp character) (find character "-_./+*!?<>=")))
              string)))

(defun string-literal (string)
  "STRING in double quotes with \\ escapes."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for character across string
          do (when (member character '(#\" #\\))
               (write-char #\\ out))
             (write-char character out))
    (write-char #\" out)))

(defun value-text (command argument value)
  "The text form of VALUE, an argument value. A value with none signals
UNPRINTABLE-ARGUMENT (restart USE-VALUE: the text to print)."
  (cond ((stringp value) (string-literal value))
        ((eq value t) "t")
        ((null value) "nil")
        ((and (keywordp value) (plain-word-p (symbol-name value)))
         (format nil ":~(~A~)" (symbol-name value)))
        ((realp value)
         (with-standard-io-syntax (prin1-to-string value)))
        (t
         (restart-case (error 'unprintable-argument :command command :argument argument
                                                    :value value)
           (use-value (text)
             :report "Print a text given now for the value."
             :interactive (lambda () (read-replacement "Text, a string (evaluated)"))
             (princ-to-string text))))))

(defun unparse-invocation (invocation)
  "The text form of INVOCATION: the external name, then every supplied argument
as :name value in declaration order.

  (unparse-invocation '(rename-item :name \"Draft\" :item 42))
  => \"rename-item :item 42 :name \\\"Draft\\\"\"

Strings are in double quotes with \\ escapes, numbers as PRIN1 prints them,
a keyword as its lower-case name behind a colon, T and NIL as such. The values
are not validated. Signals UNKNOWN-COMMAND, UNKNOWN-ARGUMENT (SKIP-ARGUMENT)
and, for a value with no text form (a list, a vector, an object),
UNPRINTABLE-ARGUMENT (USE-VALUE: the text to print for it).

(parse-invocation (unparse-invocation i)) is EQUAL to (validate-invocation i)
for every invocation whose values have a text form."
  (let* ((command (find-command (first invocation)))
         (supplied (supplied-arguments command (rest invocation)))
         (name (command-external-name command)))
    (with-output-to-string (out)
      (write-string (if (and (plain-word-p name) (alpha-char-p (char name 0)))
                        name
                        (string-literal name))
                    out)
      (loop for (argument . value) in supplied
            do (format out " :~(~A~) ~A"
                       (symbol-name (argument-name argument))
                       (value-text command argument value))))))
