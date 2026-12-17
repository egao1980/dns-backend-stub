(in-package #:dns-backend-stub/tests)

;;;; A loopback DNS server for the tests: UDP and TCP on one port of
;;;; 127.0.0.1. A handler maps (query transport) to the list of replies to
;;;; send (DNS-MESSAGEs or raw octets); NIL drops the query.

(defclass test-server ()
  ((udp :reader server-udp)
   (tcp :reader server-tcp)
   (handler :initarg :handler :reader server-handler)
   (counts :initform (make-hash-table :test 'equal) :reader server-counts)
   (lock :initform (bt:make-lock "test-server") :reader server-lock)
   (threads :initform '() :accessor server-threads)))

(defun server-port (server)
  (io-socket:udp-socket-local-port (server-udp server)))

(defun server-count (server name &optional (transport :udp))
  (bt:with-lock-held ((server-lock server))
    (gethash (list (string-downcase name) transport) (server-counts server) 0)))

(defun %note (server query transport)
  (let ((q (first (dns-message-questions query))))
    (when q
      (bt:with-lock-held ((server-lock server))
        (incf (gethash (list (string-downcase (dns-question-name q)) transport)
                       (server-counts server) 0))))))

(defun %reply-octets (reply)
  (if (typep reply 'dns-message) (encode-message reply) reply))

(defun %udp-loop (server)
  (let ((s (server-udp server))
        (buf (make-array 65535 :element-type '(unsigned-byte 8))))
    (loop
      (multiple-value-bind (n host port)
          (handler-case (io-socket:udp-receive s buf)
            (io-protocol:io-error () (values :again)))
        (cond ((null n) (return))
              ((eq n :again))
              (t
               (let ((query (handler-case (decode-message (subseq buf 0 n))
                              (dns-format-error () nil))))
                 (when query
                   (%note server query :udp)
                   (dolist (reply (funcall (server-handler server) server query :udp))
                     (handler-case (io-socket:udp-send s (%reply-octets reply) :host host :port port)
                       (io-protocol:io-error () nil)))))))))))

(defun %u16-octets (n)
  (make-array 2 :element-type '(unsigned-byte 8)
                :initial-contents (list (ldb (byte 8 8) n) (ldb (byte 8 0) n))))

(defun %tcp-serve (server stream)
  (unwind-protect
       (handler-case
           (let ((head (make-array 2 :element-type '(unsigned-byte 8))))
             (when (= 2 (read-sequence head stream))
               (let* ((len (logior (ash (aref head 0) 8) (aref head 1)))
                      (body (make-array len :element-type '(unsigned-byte 8))))
                 (when (= len (read-sequence body stream))
                   (let ((query (decode-message body)))
                     (%note server query :tcp)
                     (dolist (reply (funcall (server-handler server) server query :tcp))
                       (let ((octets (%reply-octets reply)))
                         (write-sequence (%u16-octets (length octets)) stream)
                         (write-sequence octets stream)))
                     (finish-output stream))))))
         (error () nil))
    (close stream)))

(defun %tcp-loop (server)
  (loop
    (let ((stream (handler-case (io-socket:socket-accept (server-tcp server) :read-timeout 5)
                    (io-protocol:io-error () :again))))
      (cond ((null stream) (return))
            ((eq stream :again))
            (t (%tcp-serve server stream))))))

(defun start-test-server (handler)
  (let ((server (make-instance 'test-server :handler handler)))
    (loop repeat 20
          do (let ((udp (io-socket:udp-open :host "127.0.0.1" :port 0)))
               (handler-case
                   (let ((tcp (io-socket:socket-listen "127.0.0.1"
                                                       (io-socket:udp-socket-local-port udp))))
                     (setf (slot-value server 'udp) udp
                           (slot-value server 'tcp) tcp)
                     (return))
                 (io-protocol:io-error ()
                   (io-socket:udp-close udp))))
          finally (error "no free port pair for the test server"))
    (setf (server-threads server)
          (list (bt:make-thread (lambda () (%udp-loop server)) :name "dns test server udp")
                (bt:make-thread (lambda () (%tcp-loop server)) :name "dns test server tcp")))
    server))

(defun stop-test-server (server)
  (io-socket:udp-close (server-udp server))
  (io-socket:close-listener (server-tcp server))
  (mapc #'bt:join-thread (server-threads server)))

(defmacro with-test-server ((var &optional (handler '#'zone-handler)) &body body)
  `(let ((,var (start-test-server ,handler)))
     (unwind-protect (progn ,@body)
       (stop-test-server ,var))))

;;; --- the test zone ------------------------------------------------------------------

(defun %response (query &key (rcode :noerror) answers authority (edns t))
  (make-dns-message :id (dns-message-id query) :qr t :aa t :rd (dns-message-rd query) :ra t
                    :rcode rcode :questions (dns-message-questions query)
                    :answers answers :authority authority
                    :edns (and edns (dns-message-edns query) (make-dns-edns :udp-size 1232))))

(defparameter *zone*
  (list (list "a.test" :a (list (make-record :a "a.test" :ttl 60 :address "192.0.2.1")))
        (list "a.test" :aaaa (list (make-record :aaaa "a.test" :ttl 60 :address "2001:db8::1")))
        (list "mx.test" :mx (list (make-record :mx "mx.test" :ttl 300 :preference 10 :exchange "mail.test")
                                  (make-record :mx "mx.test" :ttl 300 :preference 20 :exchange "mail2.test")))
        (list "txt.test" :txt (list (make-record :txt "txt.test" :data '("hello" "world"))))
        (list "_sip._udp.test" :srv (list (make-record :srv "_sip._udp.test" :priority 1 :weight 5
                                                                            :port 5060 :target "sip.test")))
        (list "www.test" :a (list (make-record :cname "www.test" :target "a.test")
                                  (make-record :a "a.test" :ttl 60 :address "192.0.2.1")))
        (list "www.test" :cname (list (make-record :cname "www.test" :target "a.test")))
        (list "1.2.0.192.in-addr.arpa" :ptr (list (make-record :ptr "1.2.0.192.in-addr.arpa"
                                                               :target "a.test")))
        (list "host.corp.test" :a (list (make-record :a "host.corp.test" :address "10.0.0.7")))
        (list "big.test" :a (loop for i below 100
                                  collect (make-record :a "big.test" :ttl 5
                                                                     :address (format nil "10.9.0.~d" i))))
        (list "flaky.test" :a (list (make-record :a "flaky.test" :address "192.0.2.7")))
        (list "spoof.test" :a (list (make-record :a "spoof.test" :address "192.0.2.8")))
        (list "noquestion.test" :a (list (make-record :a "noquestion.test" :address "192.0.2.10")))
        (list "noedns.test" :a (list (make-record :a "noedns.test" :address "192.0.2.9")))))

(defparameter *soa*
  (make-record :soa "test" :ttl 60 :mname "ns.test" :rname "hostmaster.test"
                           :serial 1 :refresh 2 :retry 3 :expire 4 :minimum 60))

(defun %lookup (query)
  (let* ((q (first (dns-message-questions query)))
         (name (string-downcase (dns-question-name q)))
         (type (dns-question-type q))
         (exists (find name *zone* :key #'first :test #'string=))
         (entry (find-if (lambda (e) (and (string= name (first e)) (eq type (second e)))) *zone*)))
    (cond (entry (%response query :answers (third entry)))
          (exists (%response query :authority (list *soa*)))
          (t (%response query :rcode :nxdomain :authority (list *soa*))))))

(defun %udp-limit (query)
  (let ((e (dns-message-edns query)))
    (if e (max 512 (dns-edns-udp-size e)) 512)))

(defun zone-handler (server query transport)
  (let ((name (string-downcase (dns-question-name (first (dns-message-questions query))))))
    (cond ((string= name "slow.test") nil)
          ((and (string= name "flaky.test") (= 1 (server-count server name transport))) nil)
          ((string= name "spoof.test")
           (let ((wrong (%lookup query)))
             (setf (dns-message-id wrong) (logxor (dns-message-id query) 1))
             (list wrong
                   (make-array 7 :element-type '(unsigned-byte 8) :initial-element 255)
                   (%lookup query))))
          ((string= name "noquestion.test")         ; #8: right id, no question section
           (flet ((bare (rcode &rest keys)
                    (let ((m (apply #'%response query :rcode rcode keys)))
                      (setf (dns-message-questions m) '())
                      m)))
             (list (bare :noerror :answers (list (make-record :a "noquestion.test"
                                                              :address "6.6.6.6")))
                   (bare :nxdomain)
                   (bare :servfail :answers (list (make-record :a "noquestion.test"
                                                               :address "6.6.6.7")))
                   (%lookup query))))
          ((string= name "formerr.test")
           (let ((m (%response query :rcode :formerr :edns nil)))
             (setf (dns-message-questions m) '())
             (list m)))
          ((and (string= name "noedns.test") (dns-message-edns query))
           (list (%response query :rcode :formerr :edns nil)))
          (t
           (let* ((response (%lookup query))
                  (octets (encode-message response)))
             (if (and (eq transport :udp) (> (length octets) (%udp-limit query)))
                 (let ((cut (%response query)))  ; too long for UDP: TC and nothing else
                   (setf (dns-message-tc cut) t)
                   (list cut))
                 (list response)))))))

(defun servfail-handler (server query transport)
  (declare (ignore server transport))
  (list (%response query :rcode :servfail)))
