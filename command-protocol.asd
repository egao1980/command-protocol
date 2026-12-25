(defsystem "command-protocol"
  :version "0.1.2"
  :description "Declared commands: one declaration per operation (name, typed arguments, groups, availability rule), invocations as data, pending arguments and a text form (stack-command)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "schema-protocol" "0.7.0") "policy-protocol" "sexp-protocol")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "command")
               (:file "group")
               (:file "invocation")
               (:file "availability")
               (:file "run")
               (:file "text"))
  :in-order-to ((test-op (test-op "command-protocol/tests"))))

;; logic-backend-datalog: policy-protocol evaluates through a logic-protocol
;; backend, which the program that asks loads (here: the tests).
(defsystem "command-protocol/tests"
  :description "Rove tests for command-protocol (the K0 contract)"
  :depends-on ("command-protocol"
               "logic-backend-datalog"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :serial t
  :pathname "tests"
  :components ((:file "package")
               (:file "fixtures")
               (:file "declare-test")
               (:file "group-test")
               (:file "invocation-test")
               (:file "availability-test")
               (:file "run-test")
               (:file "text-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
