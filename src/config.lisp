(in-package #:dns-backend-stub)

;;;; Resolver configuration: /etc/resolv.conf (resolv.conf(5)) on Unix, the
;;;; IP Helper API on Windows.

(defstruct resolver-config
  (nameservers '() :type list)          ; list of (host . port), host a literal
  (search '() :type list)               ; search domains, in order
  (ndots 1 :type (integer 0 15))
  (timeout 5 :type (real 0))            ; seconds per try
  (attempts 2 :type (integer 1 5))      ; rounds over the server list
  (rotate nil)                          ; start at a random server
  (use-tcp nil))                        ; options use-vc: TCP only

(defvar *resolv-conf-path* #p"/etc/resolv.conf")

(defparameter *fallback-nameservers* '(("127.0.0.1" . 53))
  "Used when the configuration names no server (glibc does the same).")

(defun %words (line)
  (let ((words '()) (start nil))
    (loop for i from 0 to (length line)
          for c = (if (< i (length line)) (char line i) #\Space)
          do (if (member c '(#\Space #\Tab #\Return))
                 (when start (push (subseq line start i) words) (setf start nil))
                 (unless start (setf start i))))
    (nreverse words)))

(defun %option-value (option prefix limit)
  (let ((n (parse-integer option :start (length prefix) :junk-allowed t)))
    (and n (min (max n 0) limit))))

(defun %nameserver (text)
  "A nameserver line's address → (host . 53), or NIL when it is not an IP
literal we can use (link-local with a zone index)."
  (when (and (not (find #\% text))
             (handler-case (ip-protocol:parse-ip text)
               (ip-protocol:ip-error () nil)))
    (cons text 53)))

(defun parse-resolv-conf (text)
  "TEXT in resolv.conf(5) form → a RESOLVER-CONFIG. Unknown lines are skipped,
as the C library does."
  (let ((config (make-resolver-config)) (servers '()))
    (with-input-from-string (in text)
      (loop for raw = (read-line in nil) while raw
            for words = (%words (subseq raw 0 (position-if (lambda (c) (member c '(#\# #\;))) raw)))
            when words
              do (let ((key (first words)) (args (rest words)))
                   (cond ((and (string= key "nameserver") args)
                          (let ((ns (%nameserver (first args))))
                            (when ns (push ns servers))))
                         ((and (string= key "domain") args)
                          (setf (resolver-config-search config) (list (first args))))
                         ((string= key "search")
                          (setf (resolver-config-search config) args))
                         ((string= key "options")
                          (dolist (o args)
                            (cond ((and (> (length o) 6) (string= "ndots:" o :end2 6))
                                   (let ((n (%option-value o "ndots:" 15)))
                                     (when n (setf (resolver-config-ndots config) n))))
                                  ((and (> (length o) 8) (string= "timeout:" o :end2 8))
                                   (let ((n (%option-value o "timeout:" 30)))
                                     (when n (setf (resolver-config-timeout config) (max n 1)))))
                                  ((and (> (length o) 9) (string= "attempts:" o :end2 9))
                                   (let ((n (%option-value o "attempts:" 5)))
                                     (when n (setf (resolver-config-attempts config) (max n 1)))))
                                  ((string= o "rotate") (setf (resolver-config-rotate config) t))
                                  ((string= o "use-vc") (setf (resolver-config-use-tcp config) t)))))))))
    (setf (resolver-config-nameservers config)
          (or (nreverse servers) (copy-list *fallback-nameservers*)))
    (setf (resolver-config-search config)
          (remove "." (mapcar (lambda (d) (string-right-trim "." d))
                              (resolver-config-search config))
                  :test #'string=))
    config))

(defun read-resolv-conf (&optional (path *resolv-conf-path*))
  "PATH (resolv.conf(5)) → a RESOLVER-CONFIG. A missing file gives the
defaults (a server on 127.0.0.1)."
  (parse-resolv-conf
   (if (probe-file path)
       (uiop:read-file-string path :external-format :iso-8859-1)
       "")))

(defun system-resolver-config ()
  "The operating system's resolver configuration: /etc/resolv.conf on Unix,
GetNetworkParams on Windows."
  #+(and sbcl win32) (windows-resolver-config)
  #-(and sbcl win32) (read-resolv-conf))
