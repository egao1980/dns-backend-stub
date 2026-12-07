(defsystem "dns-backend-stub"
  :version "0.0.1"
  :description "Pure-Lisp DNS stub resolver for dns-protocol: UDP with TCP fallback, system resolver configuration"
  :author "egao1980"
  :license "MIT"
  :depends-on ("dns-protocol")
  :serial t
  :pathname "src"
  :components ((:file "package")))
