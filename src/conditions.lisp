(in-package #:openapi-protocol)

(define-condition openapi-error (error)
  ((message :initarg :message :reader openapi-error-message :initform nil))
  (:report (lambda (c s)
             (format s "OpenAPI error~@[: ~A~]" (openapi-error-message c)))))

(define-condition unknown-schema (openapi-error)
  ((name :initarg :name :reader unknown-schema-name :initform nil))
  (:report (lambda (c s)
             (format s "Unknown schema~@[ ~S~]~@[: ~A~]"
                     (unknown-schema-name c)
                     (openapi-error-message c)))))

(define-condition unknown-format (openapi-error)
  ((format :initarg :format :reader unknown-format-format :initform nil))
  (:report (lambda (c s)
             (format s "Unknown OpenAPI format~@[ ~S~]"
                     (unknown-format-format c)))))

;;; Request binding (#2). Each request error knows its HTTP status;
;;; PROBLEM-RESPONSE turns one into an RFC 9457 problem+json response.

(define-condition request-error (openapi-error)
  ((status :initarg :status :reader request-error-status :initform 400)
   (title :initarg :title :reader request-error-title :initform "Bad Request"))
  (:report (lambda (c s)
             (format s "~A ~A~@[: ~A~]" (request-error-status c)
                     (request-error-title c) (openapi-error-message c)))))

(define-condition request-validation-error (request-error)
  ((issues :initarg :issues :reader request-validation-error-issues :initform nil
           :documentation "SCHEMA-ISSUEs; each path starts with \"path\", \"query\" or \"body\"."))
  (:default-initargs :status 422 :title "Unprocessable Content"
                     :message "request validation failed")
  (:report (lambda (c s)
             (format s "Request validation failed~%~{  ~A~%~}"
                     (mapcar (lambda (i)
                               (format nil "~{~A~^.~}: ~A"
                                       (stack-schema:schema-issue-path i)
                                       (stack-schema:schema-issue-message i)))
                             (request-validation-error-issues c))))))

(define-condition request-body-malformed (request-error)
  ()
  (:default-initargs :status 400 :title "Bad Request"
                     :message "request body is not valid JSON"))

(define-condition unsupported-media-type (request-error)
  ((content-type :initarg :content-type :reader unsupported-media-type-content-type
                 :initform nil))
  (:default-initargs :status 415 :title "Unsupported Media Type")
  (:report (lambda (c s)
             (format s "Unsupported media type ~S; expected application/json"
                     (unsupported-media-type-content-type c)))))

(define-condition request-body-too-large (request-error)
  ((limit :initarg :limit :reader request-body-too-large-limit :initform nil))
  (:default-initargs :status 413 :title "Content Too Large")
  (:report (lambda (c s)
             (format s "Request body over ~A bytes" (request-body-too-large-limit c)))))
