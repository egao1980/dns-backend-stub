(in-package #:dns-backend-stub/tests)

(deftest parse-resolv-conf-fields
  (let ((c (parse-resolv-conf "# generated
nameserver 192.0.2.53
nameserver 2001:db8::53   ; comment
nameserver fe80::1%en0
nameserver not-an-address
domain old.example
search corp.example. lan.example
options ndots:2 timeout:3 attempts:4 rotate use-vc bogus
")))
    (ok (equal '(("192.0.2.53" . 53) ("2001:db8::53" . 53)) (resolver-config-nameservers c)))
    (ok (equal '("corp.example" "lan.example") (resolver-config-search c)) "search wins over domain")
    (ok (= 2 (resolver-config-ndots c)))
    (ok (= 3 (resolver-config-timeout c)))
    (ok (= 4 (resolver-config-attempts c)))
    (ok (resolver-config-rotate c))
    (ok (resolver-config-use-tcp c))))

(deftest parse-resolv-conf-defaults
  (let ((c (parse-resolv-conf "")))
    (ok (equal '(("127.0.0.1" . 53)) (resolver-config-nameservers c)))
    (ok (null (resolver-config-search c)))
    (ok (= 1 (resolver-config-ndots c)))
    (ok (= 5 (resolver-config-timeout c)))
    (ok (= 2 (resolver-config-attempts c))))
  (let ((c (parse-resolv-conf "search a.example
domain b.example
options ndots:99 attempts:0 timeout:0")))
    (ok (equal '("b.example") (resolver-config-search c)) "the last of domain / search wins")
    (ok (= 15 (resolver-config-ndots c)))
    (ok (= 1 (resolver-config-attempts c)))
    (ok (= 1 (resolver-config-timeout c)))))

(deftest read-resolv-conf-missing-file
  (ok (equal '(("127.0.0.1" . 53))
             (resolver-config-nameservers (read-resolv-conf #p"/nonexistent/resolv.conf")))))

(deftest system-config-has-servers
  (let ((c (system-resolver-config)))
    (ok (plusp (length (resolver-config-nameservers c))))
    (ok (every (lambda (ns) (ip-protocol:parse-ip (car ns))) (resolver-config-nameservers c)))))
