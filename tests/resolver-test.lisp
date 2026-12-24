(in-package #:dns-backend-stub/tests)

(defun local-resolver (server &rest keys &key (timeout 1) (attempts 2) &allow-other-keys)
  (let ((keys (copy-list keys)))
    (remf keys :timeout) (remf keys :attempts)
    (apply #'make-stub-resolver
           :config (make-resolver-config :nameservers (list (cons "127.0.0.1" (server-port server)))
                                         :timeout timeout :attempts attempts)
           keys)))

(defun texts (records) (mapcar #'rdata-text records))

(deftest record-types
  (with-test-server (s)
    (let ((*dns-resolver* (local-resolver s)))
      (ok (equal '("192.0.2.1") (texts (resolve "a.test" :a))))
      (ok (equal '("2001:db8::1") (texts (resolve "a.test" :aaaa))))
      (ok (equal '("10 mail.test." "20 mail2.test.") (texts (resolve "mx.test" :mx))))
      (ok (equal '("hello" "world") (txt-strings (first (resolve "txt.test" :txt)))))
      (ok (equal '("1 5 5060 sip.test.") (texts (resolve "_sip._udp.test" :srv))))
      (ok (equal '("a.test.") (texts (resolve "www.test" :cname))))
      (ok (equal '("192.0.2.1") (texts (resolve "www.test" :a))) "CNAME followed")
      (ok (equal '("a.test") (reverse-lookup "192.0.2.1")))
      (ok (= 2 (length (resolve-addresses "a.test"))))
      (ok (= 60 (record-ttl (first (resolve "a.test" :a))))))))

(deftest error-codes
  (with-test-server (s)
    (let ((*dns-resolver* (local-resolver s)))
      (ok (signals (resolve "missing.test" :a) 'dns-name-error))
      (ok (signals (resolve "a.test" :mx) 'dns-no-answer)))
    (with-test-server (bad #'servfail-handler)
      (let ((*dns-resolver* (local-resolver bad)))
        (ok (signals (resolve "a.test" :a) 'dns-server-failure))
        (ok (= 1 (server-count bad "a.test")) "a SERVFAIL server is not asked again")))))

(deftest tcp-fallback
  (with-test-server (s)
    (let ((records (resolve "big.test" :a :resolver (local-resolver s))))
      (ok (= 100 (length records)))
      (ok (= 1 (server-count s "big.test" :udp)))
      (ok (= 1 (server-count s "big.test" :tcp))))
    (let ((records (resolve "a.test" :a :resolver (local-resolver s :use-tcp t))))
      (ok (= 1 (length records)))
      (ok (= 1 (server-count s "a.test" :tcp)) "use-vc: TCP only"))))

(deftest timeout-and-attempts
  (with-test-server (s)
    (let ((start (get-internal-real-time)))
      (ok (signals (resolve "slow.test" :a :resolver (local-resolver s :timeout 0.3 :attempts 2))
                   'dns-timeout))
      (let ((secs (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
        (ok (< 0.5 secs 3) (format nil "~,2f s" secs))))
    (ok (= 2 (server-count s "slow.test")) "one try per attempt")
    (ok (equal '("192.0.2.7") (texts (resolve "flaky.test" :a :resolver (local-resolver s :timeout 0.3))))
        "the second attempt gets the answer")
    (ok (signals (resolve "slow.test" :a :resolver (local-resolver s :timeout 5 :lifetime 0.4))
                 'dns-timeout)
        "lifetime bounds the whole query")))

(deftest failover
  (with-test-server (bad #'servfail-handler)
    (with-test-server (good)
      (let ((r (make-stub-resolver
                :config (make-resolver-config
                         :nameservers (list (cons "127.0.0.1" (server-port bad))
                                            (cons "127.0.0.1" (server-port good)))
                         :timeout 1))))
        (ok (equal '("192.0.2.1") (texts (resolve "a.test" :a :resolver r))))
        (ok (= 1 (server-count bad "a.test")))
        (ok (= 1 (server-count good "a.test")))))))

(deftest on-server-resolver
  ;; #7: the failover is dns-protocol's SERVER-RESOLVER, its notices included
  (with-test-server (bad #'servfail-handler)
    (with-test-server (good)
      (let ((r (make-stub-resolver
                :config (make-resolver-config
                         :nameservers (list (cons "127.0.0.1" (server-port bad))
                                            (cons "127.0.0.1" (server-port good)))
                         :timeout 1 :search '("lan.test") :ndots 2)))
            (seen '()))
        (ok (typep r 'server-resolver))
        (ok (= 1 (resolver-timeout r)))
        (ok (equal '("lan.test") (resolver-search r)))
        (ok (= 2 (length (resolver-servers r))))
        (let ((dead-port (let ((u (io-socket:udp-open :host "127.0.0.1")))
                           (prog1 (io-socket:udp-socket-local-port u) (io-socket:udp-close u)))))
          (setf (resolver-config-nameservers (stub-resolver-config r))
                (list (cons "127.0.0.1" dead-port) (cons "127.0.0.1" (server-port good))))
          (setf (resolver-config-timeout (stub-resolver-config r)) 0.5)
          (handler-bind ((dns-exchange-failed
                           (lambda (c) (push (dns-exchange-failed-server c) seen))))
            (ok (equal '("192.0.2.1") (texts (resolve "a.test." :a :resolver r)))))
          (ok (equal (list (cons "127.0.0.1" dead-port)) seen)
              "the dead server is announced with dns-exchange-failed"))))))

(deftest answer-cache
  (testing "#12: two resolves, one exchange"
    (with-test-server (s)
      (let ((r (local-resolver s :cache t)))
        (ok (typep (resolver-cache r) 'dns-cache))
        (ok (equal '("192.0.2.1") (texts (resolve "a.test" :a :resolver r))))
        (ok (equal '("192.0.2.1") (texts (resolve "a.test" :a :resolver r))))
        (ok (= 1 (server-count s "a.test")))
        (ok (= 1 (dns-cache-hits (resolver-cache r)))))))
  (testing "no cache by default"
    (with-test-server (s)
      (ok (null (resolver-cache (local-resolver s)))))))

(deftest dead-server-skipped
  (let ((dead-port (let ((u (io-socket:udp-open :host "127.0.0.1")))
                     (prog1 (io-socket:udp-socket-local-port u) (io-socket:udp-close u)))))
    (with-test-server (good)
      (let ((r (make-stub-resolver
                :config (make-resolver-config
                         :nameservers (list (cons "127.0.0.1" dead-port)
                                            (cons "127.0.0.1" (server-port good)))
                         :timeout 0.5 :attempts 1))))
        (ok (equal '("192.0.2.1") (texts (resolve "a.test" :a :resolver r))))))
    (let ((r (make-stub-resolver
              :config (make-resolver-config :nameservers (list (cons "127.0.0.1" dead-port))
                                            :timeout 0.3 :attempts 1))))
      (ok (signals (resolve "a.test" :a :resolver r) 'dns-error)))))

(deftest spoofed-and-garbage-replies-dropped
  (with-test-server (s)
    (ok (equal '("192.0.2.8") (texts (resolve "spoof.test" :a :resolver (local-resolver s)))))))

(deftest replies-without-question-dropped
  ;; #8: a NOERROR / NXDOMAIN reply, or one with records, that has no question
  ;; section is not an answer; the resolver waits for the real one.
  (with-test-server (s)
    (let ((r (local-resolver s :attempts 1)))
      (ok (equal '("192.0.2.10") (texts (resolve "noquestion.test" :a :resolver r))))
      (ok (= 1 (server-count s "noquestion.test")) "one query, the forged replies skipped"))))

(deftest formerr-without-question-accepted
  ;; Servers may drop the question on FORMERR: that reply is still taken, and
  ;; fast (not after the timeout).
  (with-test-server (s)
    (let ((r (local-resolver s :timeout 2 :attempts 1))
          (started (get-internal-real-time)))
      (handler-case (progn (resolve "formerr.test" :a :resolver r) (ok nil "no error"))
        (dns-response-error (e) (ok (eq :formerr (dns-response-error-rcode e)))))
      (ok (< (/ (- (get-internal-real-time) started) internal-time-units-per-second) 1.5)))))

(deftest edns-fallback
  (with-test-server (s)
    (ok (equal '("192.0.2.9") (texts (resolve "noedns.test" :a :resolver (local-resolver s)))))
    (ok (= 2 (server-count s "noedns.test")) "asked again without EDNS")))

(deftest search-list
  (with-test-server (s)
    (let ((r (make-stub-resolver
              :config (make-resolver-config :nameservers (list (cons "127.0.0.1" (server-port s)))
                                            :search '("lan.test" "corp.test") :timeout 1))))
      (ok (equal '("10.0.0.7") (texts (resolve "host" :a :resolver r))))
      (ok (= 1 (server-count s "host.lan.test")))
      (ok (= 0 (server-count s "host")) "found before the bare name")
      (ok (equal '("host.lan.test" "host.corp.test" "host") (resolver-candidate-names r "host")))
      (ok (equal '("a.test" "a.test.lan.test" "a.test.corp.test") (resolver-candidate-names r "a.test")))
      (ok (equal '("a.test.") (resolver-candidate-names r "a.test."))))))

(deftest resolver-edns-settings-reach-resolve
  ;; dns-backend-stub#3: RESOLVE used dns-protocol's OPT 1232 whatever the resolver said
  (let ((seen '()))
    (with-test-server (s (lambda (server query transport)
                           (push (dns-message-edns query) seen)
                           (zone-handler server query transport)))
      (resolve "a.test" :a :resolver (local-resolver s :edns nil))
      (ok (and seen (null (first seen))) ":edns nil sends no OPT record")
      (setf seen '())
      (ok (= 100 (length (resolve "big.test" :a :resolver (local-resolver s :udp-size 4096)))))
      (ok (and seen (first seen) (= 4096 (dns-edns-udp-size (first seen))))
          ":udp-size 4096 advertised")
      (ok (= 0 (server-count s "big.test" :tcp)) "no TCP fallback at 4096"))))

(deftest explicit-nil-overrides-system-config
  ;; dns-backend-stub#4: :search nil / :rotate nil / :use-tcp nil were ignored
  #+(and sbcl win32) (skip "system config comes from GetNetworkParams on Windows")
  #-(and sbcl win32)
  (let ((path (uiop:tmpize-pathname (uiop:merge-pathnames* "resolv-test.conf"
                                                           (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (with-open-file (out path :direction :output :if-exists :supersede)
             (format out "nameserver 127.0.0.1~%search lan.example corp.example~%options rotate use-vc~%"))
           (let* ((*resolv-conf-path* path)
                  (plain (make-stub-resolver))
                  (r (make-stub-resolver :search nil :rotate nil :use-tcp nil)))
             (ok (equal '("lan.example" "corp.example")
                        (resolver-config-search (stub-resolver-config plain)))
                 "the file is read")
             (ok (equal '("printer") (resolver-candidate-names r "printer")))
             (ok (null (resolver-config-rotate (stub-resolver-config r))))
             (ok (null (resolver-config-use-tcp (stub-resolver-config r))))
             (ok (resolver-config-rotate (stub-resolver-config plain)))))
      (uiop:delete-file-if-exists path))))
