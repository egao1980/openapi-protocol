(defpackage #:openapi-protocol.client
  (:use #:cl)
  (:nicknames #:stack-openapi-client)
  (:export #:client-backend
           #:send-request))

(in-package #:openapi-protocol.client)

;;;; Clients on http-protocol (#15). API-CLIENT-TRANSPORT is an HTTP-CLIENT, for
;;;; its pool, timeout and retry policy; without one HTTP:REQUEST's defaults
;;;; hold (HTTP-PROTOCOL:*HTTP-BACKEND*).

(defclass client-backend (stack-openapi:openapi-backend)
  ()
  (:documentation "Generates calls through http-protocol."))

(defun %header-alist (headers)
  (if (hash-table-p headers)
      (loop for name being the hash-keys of headers using (hash-value value)
            collect (cons name value))
      headers))

(defun send-request (request)
  "Send an API-REQUEST through http-protocol → status, headers, body octets."
  (let* ((client (stack-openapi:api-client-transport
                  (stack-openapi:api-request-client request)))
         (body (stack-openapi:api-request-body request))
         (response (apply #'http:request
                          (stack-openapi:api-request-method request)
                          (stack-openapi:api-request-url request)
                          :headers (http-protocol:protect-headers
                                    (stack-openapi:api-request-headers request))
                          (append (and body (list :content body))
                                  (and client (list :client client))))))
    (values (http-protocol:response-status response)
            (%header-alist (http-protocol:response-headers response))
            (http-protocol:response-body response))))

(defmethod stack-openapi:generate-call ((backend client-backend) request operation)
  (declare (ignore operation))
  `(send-request ,request))

(unless stack-openapi:*client-backend*
  (setf stack-openapi:*client-backend* (make-instance 'client-backend)))
