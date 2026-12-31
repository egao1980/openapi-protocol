(defpackage #:openapi-protocol.server
  (:use #:cl)
  (:nicknames #:stack-openapi-server)
  (:export #:server-backend))

(in-package #:openapi-protocol.server)

;;;; Servers on http-server-protocol (#15): a router with ADD-OPERATION routes.

(defclass server-backend (stack-openapi:openapi-backend)
  ()
  (:documentation "Generates http-server-protocol routers."))

(defmethod stack-openapi:generate-router ((backend server-backend) generation)
  (declare (ignore generation))
  '(stack-http-server:make-router))

(defmethod stack-openapi:generate-route ((backend server-backend) router handler
                                         operation generation)
  (let ((path (stack-openapi:operation-path operation)))
    (handler-case (stack-http-server:parse-route-template path)
      (stack-http-server:route-template-error (e)
        (warn 'stack-openapi:unsupported-feature
              :location (stack-openapi:operation-id operation) :name (princ-to-string e)))
      (:no-error (segments)
        (declare (ignore segments))
        `(stack-openapi:add-operation
          ,router ,path ,handler
          :method ,(stack-openapi:operation-method operation)
          ,@(stack-openapi:operation-binding operation generation))))))

(unless stack-openapi:*server-backend*
  (setf stack-openapi:*server-backend* (make-instance 'server-backend)))
