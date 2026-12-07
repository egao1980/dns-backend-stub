(in-package #:dns-backend-stub/tests)

;;; Real queries through the system's resolver configuration. Opt in with
;;; DNS_LIVE_TESTS=1: CI and offline machines skip them.

(defun live-p () (equal (uiop:getenv "DNS_LIVE_TESTS") "1"))

(deftest live-queries
  (if (not (live-p))
      (skip "set DNS_LIVE_TESTS=1 for live DNS queries")
      (let ((*dns-resolver* (make-stub-resolver)))
        (ok (plusp (length (resolve "example.com" :a))))
        (ok (plusp (length (resolve "example.com" :aaaa))))
        (ok (plusp (length (resolve "gmail.com" :mx))))
        (ok (plusp (length (resolve "google.com" :txt))))
        (ok (plusp (length (resolve "_xmpp-server._tcp.jabber.org" :srv))))
        (ok (plusp (length (reverse-lookup "8.8.8.8"))))
        (ok (signals (resolve "nonexistent.invalid" :a) 'dns-name-error)))))
