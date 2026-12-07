(in-package #:dns-backend-stub)

;;;; Windows: DNS servers and the primary domain from GetNetworkParams
;;;; (iphlpapi.dll). FIXED_INFO on 64-bit Windows:
;;;;   char HostName[132]          @0
;;;;   char DomainName[132]        @132
;;;;   IP_ADDR_STRING *CurrentDnsServer  @264
;;;;   IP_ADDR_STRING DnsServerList      @272  { Next* @0, char IpAddress[16] @8, ... }

#+(and sbcl win32)
(progn
  (sb-alien:load-shared-object "iphlpapi.dll" :dont-save t)

  (sb-alien:define-alien-routine ("GetNetworkParams" %get-network-params) (sb-alien:unsigned 32)
    (info sb-sys:system-area-pointer)
    (size (* (sb-alien:unsigned 32))))

  (defun %c-string (sap offset max)
    (with-output-to-string (s)
      (loop for i below max
            for b = (sb-sys:sap-ref-8 sap (+ offset i))
            until (zerop b)
            do (write-char (code-char b) s))))

  (defun windows-resolver-config ()
    (let ((config (make-resolver-config)))
      (sb-alien:with-alien ((size (sb-alien:unsigned 32) 0))
        (%get-network-params (sb-sys:int-sap 0) (sb-alien:addr size))
        (let ((buf (make-array (max size 1024) :element-type '(unsigned-byte 8)
                                               :initial-element 0)))
          (setf size (length buf))
          (sb-sys:with-pinned-objects (buf)
            (let* ((sap (sb-sys:vector-sap buf))
                   (rc (%get-network-params sap (sb-alien:addr size))))
              (unless (zerop rc)
                (error 'dns-error :message (format nil "GetNetworkParams failed: ~d" rc)))
              (let ((domain (%c-string sap 132 132))
                    (servers '()))
                (loop for node = (sb-sys:sap+ sap 272)
                        then (sb-sys:int-sap (sb-sys:sap-ref-64 node 0))
                      until (zerop (sb-sys:sap-int node))
                      do (let ((ns (%nameserver (%c-string node 8 16))))
                           (when ns (push ns servers))))
                (setf (resolver-config-nameservers config)
                      (or (nreverse servers) (copy-list *fallback-nameservers*)))
                (when (plusp (length domain))
                  (setf (resolver-config-search config) (list domain))))))))
      config)))
