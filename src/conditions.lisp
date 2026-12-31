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

(define-condition operation-not-implemented (request-error)
  ()
  (:default-initargs :status 501 :title "Not Implemented"))

;;; Reading and generating (#15)

(define-condition unsupported-openapi-version (openapi-error)
  ((version :initarg :version :reader unsupported-openapi-version-version :initform nil))
  (:report (lambda (c s)
             (format s "OpenAPI version ~S; 3.0 and 3.1 documents are read"
                     (unsupported-openapi-version-version c)))))

(define-condition unresolved-reference (openapi-error)
  ((reference :initarg :reference :reader unresolved-reference-reference :initform nil))
  (:report (lambda (c s)
             (format s "Unresolved reference ~A~@[: ~A~]"
                     (unresolved-reference-reference c) (openapi-error-message c)))))

(define-condition no-openapi-backend (openapi-error)
  ()
  (:report "No generator backend: load openapi-protocol/client or openapi-protocol/server, or pass one"))

(define-condition unsupported-feature (style-warning)
  ((location :initarg :location :reader unsupported-feature-location :initform nil
             :documentation "Operation id or reference.")
   (name :initarg :name :reader unsupported-feature-name :initform nil))
  (:documentation "Something in a document the generated code leaves out.")
  (:report (lambda (c s)
             (format s "~A: ~A" (unsupported-feature-location c) (unsupported-feature-name c)))))

;;; Generated clients (#15)

(define-condition missing-argument (openapi-error)
  ((operation-id :initarg :operation-id :reader missing-argument-operation-id)
   (name :initarg :name :reader missing-argument-name))
  (:report (lambda (c s)
             (format s "~A needs a value for ~A" (missing-argument-operation-id c)
                     (missing-argument-name c)))))

(define-condition api-response-error (openapi-error)
  ((operation-id :initarg :operation-id :reader api-response-error-operation-id)
   (status :initarg :status :reader api-response-error-status)
   (headers :initarg :headers :initform '() :reader api-response-error-headers)
   (body :initarg :body :initform nil :reader api-response-error-body
         :documentation "Decoded as the document says, else as far as it goes."))
  (:documentation "A response a caller cannot use as a result.")
  (:report (lambda (c s)
             (format s "~A answered ~D" (api-response-error-operation-id c)
                     (api-response-error-status c)))))

(define-condition api-client-error (api-response-error) ()
  (:documentation "Status 400 to 499."))

(define-condition api-server-error (api-response-error) ()
  (:documentation "Status 500 and up."))

(define-condition api-response-mismatch (api-response-error)
  ((cause :initarg :cause :initform nil :reader api-response-mismatch-cause))
  (:documentation "The body is not what the document says. Restart CONTINUE uses it
unchecked.")
  (:report (lambda (c s)
             (format s "~A answered ~D with a body off the document: ~A"
                     (api-response-error-operation-id c) (api-response-error-status c)
                     (api-response-mismatch-cause c)))))
