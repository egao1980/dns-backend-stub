(in-package #:dns-backend-stub)

;;;; The stub resolver: send the query to each configured server over UDP
;;;; (io-socket), fall back to TCP when the answer is truncated, retry and time
;;;; out as resolv.conf says.

(defclass stub-resolver (server-resolver)
  ((config :initarg :config :initform nil :accessor %config
           :documentation "A RESOLVER-CONFIG; NIL reads the system one on first use.")
   (edns :initarg :edns :initform t :reader stub-resolver-edns
         :documentation "Send EDNS0 (an OPT record) with each query.")
   (udp-size :initarg :udp-size :initform 1232 :reader stub-resolver-udp-size
             :documentation "UDP payload size advertised with EDNS0."))
  (:documentation "A pure-Lisp stub resolver (RFC 1035 §7) for DNS-PROTOCOL: a
SERVER-RESOLVER whose servers, timeout, attempts, rotation, search list and
ndots come from its RESOLVER-CONFIG, and whose exchange is UDP with TCP
fallback. LIFETIME bounds one query (see SERVER-RESOLVER)."))

(defun stub-resolver-config (resolver)
  "RESOLVER's RESOLVER-CONFIG (the system one, read once, when none was given)."
  (or (%config resolver)
      (setf (%config resolver) (system-resolver-config))))

;;; SERVER-RESOLVER's settings, read from the config (the system one is read on
;;; first use, not at load).
(defmethod resolver-servers ((r stub-resolver))
  (resolver-config-nameservers (stub-resolver-config r)))

(defmethod resolver-timeout ((r stub-resolver))
  (resolver-config-timeout (stub-resolver-config r)))

(defmethod resolver-attempts ((r stub-resolver))
  (resolver-config-attempts (stub-resolver-config r)))

(defmethod resolver-rotate ((r stub-resolver))
  (resolver-config-rotate (stub-resolver-config r)))

(defmethod resolver-search ((r stub-resolver))
  (resolver-config-search (stub-resolver-config r)))

(defmethod resolver-ndots ((r stub-resolver))
  (resolver-config-ndots (stub-resolver-config r)))

(defun make-stub-resolver (&key config nameservers (search nil search-p) ndots timeout
                             attempts (rotate nil rotate-p) (use-tcp nil use-tcp-p)
                             (edns t) (udp-size 1232) lifetime cache)
  "A STUB-RESOLVER. CONFIG (a RESOLVER-CONFIG) defaults to the system's; the
other keys override its fields. SEARCH, ROTATE and USE-TCP override when given,
NIL included (:SEARCH NIL drops resolv.conf's search list).
NAMESERVERS: list of \"addr\" or (\"addr\" . port). EDNS and UDP-SIZE apply
to every query RESOLVE sends. CACHE: NIL (default), T (a fresh DNS-CACHE) or a
DNS-CACHE to share."
  (let ((c (copy-resolver-config (or config (system-resolver-config)))))
    (when nameservers
      (setf (resolver-config-nameservers c)
            (mapcar (lambda (ns) (if (consp ns) ns (cons ns 53))) nameservers)))
    (when search-p (setf (resolver-config-search c) search))
    (when ndots (setf (resolver-config-ndots c) ndots))
    (when timeout (setf (resolver-config-timeout c) timeout))
    (when attempts (setf (resolver-config-attempts c) attempts))
    (when rotate-p (setf (resolver-config-rotate c) (and rotate t)))
    (when use-tcp-p (setf (resolver-config-use-tcp c) (and use-tcp t)))
    (make-instance 'stub-resolver :config c :edns edns :udp-size udp-size
                                  :lifetime lifetime :cache cache)))

(defmethod resolver-make-query ((r stub-resolver) name type class)
  "RESOLVE's queries carry this resolver's EDNS settings (dns-backend-stub#3)."
  (make-query name type :class class :edns (stub-resolver-edns r)
                        :udp-size (stub-resolver-udp-size r)))

;;; --- one exchange with one server -------------------------------------------------

(defun %udp-exchange (query wire host port)
  "Send WIRE over UDP and wait for the matching response. Datagrams that do not
decode or do not match (spoofed, stale) are dropped."
  (io-socket:with-udp-socket (s :connect-host host :connect-port port)
    (io-socket:udp-send s wire)
    (let ((buf (make-array 65535 :element-type '(unsigned-byte 8))))
      (loop
        (let ((n (io-socket:udp-receive s buf)))
          (when n
            (let ((response (handler-case (decode-message (subseq buf 0 n))
                              (dns-format-error () nil))))
              (when (and response (response-matches-query-p query response))
                (return response)))))))))

(defun %read-fully (stream n)
  (let* ((buf (make-array n :element-type '(unsigned-byte 8)))
         (got (read-sequence buf stream)))
    (unless (= got n)
      (error 'dns-format-error :message (format nil "TCP stream ended after ~d of ~d octets" got n)))
    buf))

(defun %tcp-exchange (query wire host port)
  "Send WIRE over TCP (two-octet length prefix, RFC 1035 §4.2.2) → the response."
  (let ((stream (io-socket:socket-connect host port)))
    (unwind-protect
         (progn
           (write-sequence (make-array 2 :element-type '(unsigned-byte 8)
                                         :initial-contents (list (ldb (byte 8 8) (length wire))
                                                                 (ldb (byte 8 0) (length wire))))
                           stream)
           (write-sequence wire stream)
           (finish-output stream)
           (let* ((head (%read-fully stream 2))
                  (response (decode-message (%read-fully stream (logior (ash (aref head 0) 8)
                                                                        (aref head 1))))))
             (unless (response-matches-query-p query response)
               (error 'dns-format-error :message "TCP response does not match the query"))
             response))
      (close stream))))

(defun query-server (query host port &key (timeout 5) use-tcp)
  "Send QUERY (a DNS-MESSAGE) to the server at HOST:PORT. UDP first, TCP when
USE-TCP, when the query is too long for UDP, or when the UDP answer is
truncated. TIMEOUT bounds the whole exchange. → the response.
Signals DNS-TIMEOUT, DNS-FORMAT-ERROR, or IO-SOCKET-ERROR (unreachable)."
  (let ((wire (encode-message query)))
    (handler-case
        (io-socket:with-io-deadline (timeout)
          (if (or use-tcp (> (length wire) 512))
              (%tcp-exchange query wire host port)
              (let ((response (%udp-exchange query wire host port)))
                (if (dns-message-tc response)
                    (%tcp-exchange query wire host port)
                    response))))
      (io-socket:io-timeout (e)
        (error 'dns-timeout :seconds timeout :cause e
                            :name (%qname query) :rr-type (%qtype query))))))

(defun %qname (m) (let ((q (first (dns-message-questions m)))) (and q (dns-question-name q))))
(defun %qtype (m) (let ((q (first (dns-message-questions m)))) (and q (dns-question-type q))))

;;; --- the protocol -----------------------------------------------------------------

(defun %without-edns (query)
  (let ((q (copy-dns-message query)))
    (setf (dns-message-edns q) nil)
    q))

(defmethod resolver-exchange ((r stub-resolver) server query &key timeout authenticate)
  "One exchange with SERVER, a (host . port): QUERY-SERVER, and once more without
EDNS when a server that does not know it answers FORMERR or NOTIMP. Network
failures become DNS-TRANSPORT-ERRORs, so the next server is asked."
  (declare (ignore authenticate))
  (let ((use-tcp (resolver-config-use-tcp (stub-resolver-config r)))
        (started (get-internal-real-time)))
    (handler-case
        (let ((response (query-server query (car server) (cdr server)
                                      :timeout timeout :use-tcp use-tcp)))
          (if (and (dns-message-edns query)
                   (member (dns-message-rcode response) '(:formerr :notimp))
                   (null (dns-message-edns response)))
              (query-server (%without-edns query) (car server) (cdr server)
                            :timeout (max 0.001 (- timeout
                                                   (/ (- (get-internal-real-time) started)
                                                      internal-time-units-per-second)))
                            :use-tcp use-tcp)
              response))
      (io-protocol:io-error (e)
        (error 'dns-transport-error :server server :cause e
                                    :message (princ-to-string e))))))

(defmethod resolver-query ((r stub-resolver) message)
  "MESSAGE with this resolver's EDNS settings when it has no OPT record; the
failover is SERVER-RESOLVER's."
  (call-next-method r (if (and (stub-resolver-edns r) (null (dns-message-edns message)))
                          (let ((q (copy-dns-message message)))
                            (setf (dns-message-edns q)
                                  (make-dns-edns :udp-size (stub-resolver-udp-size r)))
                            q)
                          message)))

(unless dns-protocol:*dns-resolver*
  (setf dns-protocol:*dns-resolver* (make-instance 'stub-resolver)))
