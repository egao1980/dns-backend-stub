(in-package #:dns-backend-stub)

;;;; The stub resolver: send the query to each configured server over UDP
;;;; (io-socket), fall back to TCP when the answer is truncated, retry and time
;;;; out as resolv.conf says.

(defclass stub-resolver (dns-resolver)
  ((config :initarg :config :initform nil :accessor %config
           :documentation "A RESOLVER-CONFIG; NIL reads the system one on first use.")
   (edns :initarg :edns :initform t :reader stub-resolver-edns
         :documentation "Send EDNS0 (an OPT record) with each query.")
   (udp-size :initarg :udp-size :initform 1232 :reader stub-resolver-udp-size
             :documentation "UDP payload size advertised with EDNS0.")
   (lifetime :initarg :lifetime :initform nil :reader stub-resolver-lifetime
             :documentation "Upper bound in seconds for one RESOLVER-QUERY, all
servers and attempts included. NIL: timeout × attempts × servers."))
  (:documentation "A pure-Lisp stub resolver (RFC 1035 §7) for DNS-PROTOCOL."))

(defun stub-resolver-config (resolver)
  "RESOLVER's RESOLVER-CONFIG (the system one, read once, when none was given)."
  (or (%config resolver)
      (setf (%config resolver) (system-resolver-config))))

(defun make-stub-resolver (&key config nameservers (search nil search-p) ndots timeout
                                attempts (rotate nil rotate-p) (use-tcp nil use-tcp-p)
                                (edns t) (udp-size 1232) lifetime)
  "A STUB-RESOLVER. CONFIG (a RESOLVER-CONFIG) defaults to the system's; the
other keys override its fields. SEARCH, ROTATE and USE-TCP override when given,
NIL included (:SEARCH NIL drops resolv.conf's search list).
NAMESERVERS: list of \"addr\" or (\"addr\" . port). EDNS and UDP-SIZE apply
to every query RESOLVE sends."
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
                                  :lifetime lifetime)))

(defmethod resolver-make-query ((r stub-resolver) name type class)
  "RESOLVE's queries carry this resolver's EDNS settings (dns-backend-stub#3)."
  (make-query name type :class class :edns (stub-resolver-edns r)
                        :udp-size (stub-resolver-udp-size r)))

;;; --- one exchange with one server -------------------------------------------------

(defparameter *questionless-rcodes* '(:formerr :notimp :servfail :refused)
  "Response codes with which a reply may leave out the question section (some
servers drop it on FORMERR). Such a reply carries no records and only makes the
resolver ask elsewhere.")

(defun %matches-p (query response)
  "RESPONSE answers QUERY: same id, QR set, same question. A reply with no
question matches only with an error rcode of *QUESTIONLESS-RCODES* and empty
answer and authority sections (dns-backend-stub#8)."
  (and (= (dns-message-id query) (dns-message-id response))
       (dns-message-qr response)
       (let ((q (dns-message-questions query)) (r (dns-message-questions response)))
         (if (null r)
             (and (member (dns-message-rcode response) *questionless-rcodes*)
                  (null (dns-message-answers response))
                  (null (dns-message-authority response)))
             (and (= (length q) (length r))
                  (every (lambda (a b)
                           (and (name-equal (dns-question-name a) (dns-question-name b))
                                (eql (dns-question-type a) (dns-question-type b))
                                (eql (dns-question-class a) (dns-question-class b))))
                         q r))))))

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
              (when (and response (%matches-p query response))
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
             (unless (%matches-p query response)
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

(defparameter *retry-elsewhere-rcodes* '(:servfail :refused :notimp :formerr)
  "Response codes after which the next server is asked.")

(defun %without-edns (query)
  (let ((q (copy-dns-message query)))
    (setf (dns-message-edns q) nil)
    q))

(defmethod resolver-query ((r stub-resolver) message)
  (let* ((config (stub-resolver-config r))
         (servers (resolver-config-nameservers config))
         (servers (if (and (resolver-config-rotate config) (rest servers))
                      (let ((k (random (length servers))))
                        (append (nthcdr k servers) (subseq servers 0 k)))
                      servers))
         (timeout (resolver-config-timeout config))
         (lifetime (or (stub-resolver-lifetime r)
                       (* timeout (resolver-config-attempts config) (length servers))))
         (query (if (and (stub-resolver-edns r) (null (dns-message-edns message)))
                    (let ((q (copy-dns-message message)))
                      (setf (dns-message-edns q)
                            (make-dns-edns :udp-size (stub-resolver-udp-size r)))
                      q)
                    message))
         (started (get-internal-real-time))
         (errors '())
         (error-response nil)
         (done '()))                    ; servers that answered with an error code
    (flet ((left ()
             (- lifetime (/ (- (get-internal-real-time) started)
                            internal-time-units-per-second))))
      (dotimes (attempt (resolver-config-attempts config))
        (dolist (server servers)
          (unless (member server done :test #'equal)
            (when (<= (left) 0)
              (return))
            (handler-case
                (let ((response (query-server query (car server) (cdr server)
                                              :timeout (min timeout (left))
                                              :use-tcp (resolver-config-use-tcp config))))
                  ;; a server that does not know EDNS: ask once more without it
                  (when (and (dns-message-edns query)
                             (member (dns-message-rcode response) '(:formerr :notimp))
                             (null (dns-message-edns response)))
                    (setf response (query-server (%without-edns query) (car server) (cdr server)
                                                 :timeout (max 0.001 (min timeout (left)))
                                                 :use-tcp (resolver-config-use-tcp config))))
                  (if (member (dns-message-rcode response) *retry-elsewhere-rcodes*)
                      (progn (push server done)
                             (setf error-response response)
                             (push (cons server (make-condition 'dns-response-error
                                                                :rcode (dns-message-rcode response)
                                                                :response response))
                                   errors))
                      (return-from resolver-query response)))
              (dns-error (e) (push (cons server e) errors))
              (io-protocol:io-error (e) (push (cons server e) errors))))))
      (cond (error-response error-response)
            ((and errors (every (lambda (e) (typep (cdr e) 'dns-timeout)) errors))
             (error 'dns-timeout :seconds lifetime
                                 :name (%qname message) :rr-type (%qtype message)))
            (t (error 'dns-no-nameservers
                      :errors (reverse errors)
                      :name (%qname message) :rr-type (%qtype message)
                      :message (if errors
                                   (princ-to-string (cdr (first errors)))
                                   "lifetime used up")))))))

(defmethod resolver-candidate-names ((r stub-resolver) name)
  "resolv.conf rules: a name with a final dot is tried alone; one with at
least NDOTS dots is tried as is first, then with each search domain; a shorter
one goes through the search domains first."
  (let* ((config (stub-resolver-config r))
         (search (resolver-config-search config)))
    (cond ((and (plusp (length name)) (char= #\. (char name (1- (length name)))))
           (list name))
          ((null search) (list name))
          (t (let ((expanded (mapcar (lambda (d) (format nil "~a.~a" name d)) search)))
               (if (>= (count #\. name) (resolver-config-ndots config))
                   (cons name expanded)
                   (append expanded (list name))))))))

(unless dns-protocol:*dns-resolver*
  (setf dns-protocol:*dns-resolver* (make-instance 'stub-resolver)))
