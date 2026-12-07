(defpackage #:dns-backend-stub
  (:use #:cl #:dns-protocol)
  (:export
   ;; configuration
   #:resolver-config #:make-resolver-config #:copy-resolver-config
   #:resolver-config-nameservers #:resolver-config-search #:resolver-config-ndots
   #:resolver-config-timeout #:resolver-config-attempts #:resolver-config-rotate
   #:resolver-config-use-tcp
   #:parse-resolv-conf #:read-resolv-conf #:system-resolver-config
   #:*resolv-conf-path*
   ;; resolver
   #:stub-resolver #:make-stub-resolver #:stub-resolver-config
   #:stub-resolver-udp-size #:stub-resolver-edns #:stub-resolver-lifetime
   #:query-server))

(in-package #:dns-backend-stub)
