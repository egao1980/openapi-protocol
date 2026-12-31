(in-package #:openapi-protocol)

;;;; The model of a read document (#15). Every object keeps the JSON object it
;;;; was read from (API-SOURCE), so what the model does not know (x- keys,
;;;; unknown keys) is still there. In schemas, $ref is an absolute URI.

(defclass api-node ()
  ((source :initarg :source :initform nil :reader api-source
           :documentation "The JSON object (equal hash) this was read from."))
  (:documentation "Base class of the model."))

(defclass api (api-node)
  ((openapi-version :initarg :openapi-version :reader api-openapi-version)
   (title :initarg :title :initform nil :reader api-title)
   (version :initarg :version :initform nil :reader api-version)
   (description :initarg :description :initform nil :reader api-description)
   (servers :initarg :servers :initform '() :reader api-servers
            :documentation "Server URLs, variables replaced by their defaults.")
   (operations :initarg :operations :initform '() :reader api-operations)
   (schemas :initarg :schemas :initform '() :reader api-schemas
            :documentation "Alist component name → reference URI of the schema.")
   (security-schemes :initarg :security-schemes :initform '()
                     :reader api-security-schemes
                     :documentation "Alist name → Security Scheme Object.")
   (base-uri :initarg :base-uri :reader api-base-uri
             :documentation "What relative references of API-SOURCE are relative to.")
   (documents :initarg :documents :reader %api-documents))
  (:documentation "An OpenAPI document as PARSE-API reads it."))

(defclass api-operation (api-node)
  ((id :initarg :id :reader operation-id)
   (method :initarg :method :reader operation-method :documentation "A keyword, :GET.")
   (path :initarg :path :reader operation-path
         :documentation "Path template, without spaces at the end.")
   (path-key :initarg :path-key :reader operation-path-key
             :documentation "The key under \"paths\", as the document has it.")
   (summary :initarg :summary :initform nil :reader operation-summary)
   (description :initarg :description :initform nil :reader operation-description)
   (tags :initarg :tags :initform '() :reader operation-tags)
   (deprecated :initarg :deprecated :initform nil :reader operation-deprecated-p)
   (parameters :initarg :parameters :initform '() :reader operation-parameters
               :documentation "API-PARAMETERs, those of the path item included.")
   (request-body :initarg :request-body :initform nil :reader operation-request-body)
   (responses :initarg :responses :initform '() :reader operation-responses
              :documentation "API-RESPONSEs in document order.")
   (security :initarg :security :initform '() :reader operation-security
             :documentation "Alternatives, each a list of security scheme names.")))

(defclass api-parameter (api-node)
  ((name :initarg :name :reader api-parameter-name)
   (in :initarg :in :reader api-parameter-in :documentation ":PATH :QUERY :HEADER :COOKIE")
   (required :initarg :required :initform nil :reader api-parameter-required-p)
   (style :initarg :style :reader api-parameter-style)
   (explode :initarg :explode :reader api-parameter-explode-p)
   (schema :initarg :schema :initform t :reader api-parameter-schema)
   (content-type :initarg :content-type :initform nil :reader api-parameter-content-type
                 :documentation "Media type of a parameter described by content, or NIL.")
   (description :initarg :description :initform nil :reader api-parameter-description)))

(defclass api-body (api-node)
  ((required :initarg :required :initform nil :reader api-body-required-p)
   (content :initarg :content :initform '() :reader api-body-content
            :documentation "Alist media type → JSON Schema (T: any).")))

(defclass api-response (api-node)
  ((status :initarg :status :reader api-response-status
           :documentation "An integer, :1XX … :5XX or :DEFAULT.")
   (description :initarg :description :initform nil :reader api-response-description)
   (headers :initarg :headers :initform '() :reader api-response-headers
            :documentation "Alist name → Header Object.")
   (content :initarg :content :initform '() :reader api-response-content
            :documentation "Alist media type → JSON Schema (T: any).")))

(defmethod print-object ((api api) stream)
  (print-unreadable-object (api stream :type t)
    (format stream "~A ~A, ~D operation~:P" (api-title api) (api-version api)
            (length (api-operations api)))))

(defmethod print-object ((operation api-operation) stream)
  (print-unreadable-object (operation stream :type t)
    (format stream "~A ~A ~A" (operation-id operation) (operation-method operation)
            (operation-path operation))))

(defmethod print-object ((parameter api-parameter) stream)
  (print-unreadable-object (parameter stream :type t)
    (format stream "~A ~A" (api-parameter-in parameter) (api-parameter-name parameter))))

(defmethod print-object ((response api-response) stream)
  (print-unreadable-object (response stream :type t)
    (format stream "~A" (api-response-status response))))

(defun find-operation (api id)
  "The operation of API named ID (a string), or NIL."
  (find id (api-operations api) :key #'operation-id :test #'string=))
