(in-package #:command-protocol)

;;;; RUN-COMMAND: validate, complete, available, runnable, call.

(defun call-arguments (command invocation)
  "The keyword arguments for COMMAND's function: the supplied values of the
normalized INVOCATION and the defaults of the arguments it leaves out, in
declaration order."
  (let ((supplied (rest invocation)))
    (loop for argument in (command-arguments command)
          for tail = (loop for tail on supplied by #'cddr
                           when (eq (first tail) (argument-name argument))
                             return tail)
          if tail
            append (list (argument-name argument) (second tail))
          else if (argument-default-p argument)
                 append (list (argument-name argument) (argument-default argument)))))

(defun run-command (invocation context &key coerce)
  "Run INVOCATION in CONTEXT and return the values of the command's function.

1. VALIDATE-INVOCATION (COERCE as there), with its conditions and restarts.
2. Arguments missing: COMMAND-INCOMPLETE; restart SUPPLY-ARGUMENTS takes a
   plist, validates it the same way, and the run goes on.
3. COMMAND-AVAILABILITY: :FORBID signals COMMAND-UNAVAILABLE; :ASK signals
   COMMAND-NEEDS-APPROVAL with the restarts APPROVE (run it) and DENY (signal
   COMMAND-UNAVAILABLE).
4. No :FUNCTION: COMMAND-NOT-RUNNABLE; restart USE-VALUE takes a function.
5. The function is called with CONTEXT, then the arguments as keywords,
   defaults included: (funcall f context :item 42 :name \"Draft\").

Nothing here is asynchronous: a consumer that must not block runs it as a task
or routes the invocation as a message instead."
  (let* ((invocation (validate-invocation invocation :coerce coerce))
         (command (find-command (first invocation))))
    (loop
      (let ((missing (missing-arguments invocation)))
        (when (null missing)
          (return))
        (restart-case (error 'command-incomplete :invocation invocation :missing missing)
          (supply-arguments (plist)
            :report "Supply the missing arguments as a plist; the run goes on."
            :interactive (lambda () (read-replacement "Arguments, a plist (evaluated)"))
            (loop for (key value) on plist by #'cddr
                  do (setf invocation
                           (supply-argument invocation key value :coerce coerce)))
            (setf invocation (validate-invocation invocation))))))
    (multiple-value-bind (effect reason decision) (command-availability invocation context)
      (flet ((unavailable ()
               (error 'command-unavailable :invocation invocation :reason reason
                                           :decision decision)))
        (case effect
          (:permit)
          (:ask
           (restart-case (error 'command-needs-approval :invocation invocation
                                                        :reason reason :decision decision)
             (approve ()
               :report "Run the command."
               nil)
             (deny ()
               :report "Do not run it: signal COMMAND-UNAVAILABLE."
               (unavailable))))
          ;; :FORBID, and anything a policy may answer that is not a permission.
          (t (unavailable)))))
    (let ((function (or (command-function command)
                        (restart-case (error 'command-not-runnable :command command)
                          (use-value (function)
                            :report "Call a function given now."
                            :interactive (lambda () (read-replacement "Function (evaluated)"))
                            function)))))
      (apply function context (call-arguments command invocation)))))
