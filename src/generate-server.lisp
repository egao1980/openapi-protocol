(in-package #:openapi-protocol)

;;;; API model → the forms of a server (#15). GENERATE-ROUTER and GENERATE-ROUTE
;;;; are what a server backend must have.

(defvar *server-backend* nil
  "Backend of DEFINE-SERVER and WRITE-SERVER. The system openapi-protocol/server sets it.")

(defgeneric generate-router (backend generation)
  (:documentation "A form that makes an empty router, or whatever the server
library collects routes in."))

(defgeneric generate-route (backend router handler operation generation)
  (:documentation "A form that adds OPERATION to the router the variable ROUTER
holds, or NIL when the library cannot route it (after an UNSUPPORTED-FEATURE
warning). HANDLER is a form for the handler. OPERATION-BINDING gives the schemas
of the request."))

(defgeneric generate-server (backend api &key name prefix schema-package operations)
  (:documentation "A list of top-level forms: the schema classes and a function
MAKE-NAME-ROUTER with a keyword argument per operation, its handler. An operation
without one answers 501. The keywords are as for GENERATE-CLIENT."))

(defun %parameters-schema (generation operation in)
  "The parameters of OPERATION in the place IN as one object schema → what
API-SCHEMA takes, or NIL without any."
  (let ((properties (make-hash-table :test #'equal)) (required '()))
    (flet ((add (name schema required-p)
             (setf (gethash name properties) schema)
             (when required-p (push name required))))
      (dolist (parameter (operation-parameters operation))
        (when (eq in (api-parameter-in parameter))
          (let* ((name (api-parameter-name parameter))
                 (schema (api-parameter-schema parameter))
                 (target (%dereference (%api-documents (generation-api generation)) schema))
                 (type (%get target "type"))
                 (object-p (member "object" (if (stringp type) (list type) (%items type))
                                   :test #'equal))
                 (array-p (member "array" (%schema-types generation schema) :test #'equal)))
            (cond
              ((and (eq in :header)
                    (member name '("accept" "content-type" "authorization")
                            :test #'string-equal)))
              ((or (api-parameter-content-type parameter)
                   (not (member (api-parameter-style parameter) '(:form :simple)))
                   (and (or array-p object-p)
                        (not (and (eq in :query) (api-parameter-explode-p parameter)))))
               (%unsupported operation "~(~A~) parameter ~A is not bound: its serialization"
                             in name))
              (object-p
               ;; each member is a query parameter of its own
               (loop for (k . v) in (%members (%get target "properties"))
                     do (add k v nil)))
              (t (add name schema (api-parameter-required-p parameter))))))))
    (when (plusp (hash-table-count properties))
      (bundle-schema (generation-bundle generation)
                     (%table "type" "object" "properties" properties
                             "required" (coerce (nreverse required) 'vector))
                     (%hint operation (string-downcase in))))))

(defun operation-binding (operation generation)
  "The request binding of OPERATION as arguments for MAKE-OPERATION-SPEC and
ADD-OPERATION, a list of forms."
  (let* ((package (generation-schema-package generation))
         (body (operation-request-body operation))
         (json (and body (find-if #'%json-media-type-p (api-body-content body) :key #'car))))
    (flet ((schema (key designator)
             (and designator `(,key (api-schema ,package ',designator)))))
      (when (find :cookie (operation-parameters operation) :key #'api-parameter-in)
        (%unsupported operation "cookie parameters are not bound"))
      (when (and body (not json))
        (let ((type (car (first (api-body-content body)))))
          (when (or (uiop:string-prefix-p "multipart/" type)
                    (string-equal type "application/x-www-form-urlencoded"))
            (%unsupported operation "~A body is not bound" type))))
      `(:operation-id ,(operation-id operation)
        ,@(and (operation-summary operation) `(:summary ',(operation-summary operation)))
        ,@(and (operation-tags operation) `(:tags ',(operation-tags operation)))
        ,@(schema :path (%parameters-schema generation operation :path))
        ,@(schema :query (%parameters-schema generation operation :query))
        ,@(schema :header (%parameters-schema generation operation :header))
        ,@(and json (schema :body (bundle-schema (generation-bundle generation) (cdr json)
                                                 (%hint operation "body"))))
        ,@(and json (not (api-body-required-p body)) '(:body-required nil))
        :responses ',(loop for response in (operation-responses operation)
                           for status = (api-response-status response)
                           collect (cons (if (keywordp status) (string-upcase status) status)
                                         (or (api-response-description response) "")))))))

(defun %route-shape (operation)
  "Method and path of OPERATION, equal for two operations one router cannot
tell apart."
  (list (operation-method operation)
        (with-output-to-string (out)
          (loop with inside = nil
                for c across (operation-path operation)
                do (case c
                     (#\{ (setf inside t) (write-string "{}" out))
                     (#\} (setf inside nil))
                     (t (unless inside (write-char c out))))))))

(defmethod generate-server (backend api &rest keys
                            &key name prefix schema-package operations)
  (declare (ignore prefix schema-package operations))
  (let* ((generation (apply #'%start-generation backend api keys))
         (used (%table "router" t))
         (router (intern "ROUTER")) (shapes '()) (handlers '()) (routes '()))
    (dolist (operation (generation-operations generation))
      (let ((shape (%route-shape operation)))
        (if (member shape shapes :test #'equal)
            (%unsupported operation "~A ~A is another operation's route"
                          (operation-method operation) (operation-path operation))
            (let* ((key (%operation-name generation operation))
                   (handler (%variable key used))
                   (route (generate-route backend router handler operation generation)))
              (when route
                (push shape shapes)
                (push `((,(intern (string-upcase key) :keyword) ,handler)
                        (not-implemented ',(operation-id operation)))
                      handlers)
                (push route routes))))))
    (list (%schemas-form generation)
          `(defun ,(%own-symbol (format nil "make-~A-router" name))
               (&key ,@(nreverse handlers))
             ,(format nil "A router for ~A ~A, a handler per operation."
                      (api-title api) (api-version api))
             (let ((,router ,(generate-router backend generation)))
               ,@(nreverse routes)
               ,router)))))

(defmacro define-server (name &body options)
  "Define MAKE-NAME-ROUTER from an OpenAPI document, read at compile time. See
GENERATE-SERVER; the options are those of DEFINE-CLIENT without :base-url."
  (%expand #'generate-server *server-backend* name options
           '(:prefix :schema-package :operations)))

(defun write-server (api pathname &rest keys &key (backend *server-backend*) package
                     &allow-other-keys)
  "As WRITE-CLIENT, for GENERATE-SERVER."
  (%write #'generate-server backend api pathname package
          (uiop:remove-plist-keys '(:backend :package) keys)))
