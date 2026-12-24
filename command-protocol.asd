(defsystem "command-protocol"
  :version "0.0.1"
  :description "Declared commands: one declaration per operation (name, typed arguments, groups, availability rule), invocations as data, pending arguments and a text form (stack-command)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ()
  :serial t
  :pathname "src"
  :components ((:file "package")))
