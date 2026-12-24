(defsystem "dns-backend-stub"
  :version "0.2.0"
  :description "Pure-Lisp DNS stub resolver for dns-protocol: UDP with TCP fallback, retries and timeouts, system resolver configuration"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "dns-protocol" "0.9.0") "ip-protocol" "io-protocol" (:version "io-socket" "0.9.1") "uiop"
               ;; the secrets backend: query ids (dns-protocol 0.4.0) come from its CSPRNG
               (:version "crypto-backend-ironclad" "0.6.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "config")
               (:file "windows")
               (:file "resolver"))
  :in-order-to ((test-op (test-op "dns-backend-stub/tests"))))

(defsystem "dns-backend-stub/tests"
  :depends-on ("dns-backend-stub" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2") "bordeaux-threads")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "server")
               (:file "config-test")
               (:file "resolver-test")
               (:file "live-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
