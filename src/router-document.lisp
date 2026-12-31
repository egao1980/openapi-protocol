(in-package #:openapi-protocol)

;;;; Paths from an http-server-protocol router (#2). Every route becomes an
;;;; operation; one added with ADD-OPERATION carries its OPERATION-SPEC, so
;;;; parameters and request body come from the schemas that bind requests.

(defun openapi-template (template)
  "Router TEMPLATE (\"/items/{id:int}\") → OpenAPI path (\"/items/{id}\")."
  (format nil "/~{~A~^/~}"
          (mapcar (lambda (s)
                    (if (stringp s) s (format nil "{~A}" (stack-http-server:parameter-name s))))
                  (stack-http-server:parse-route-template template))))

(defun %converter-schema (converter)
  (let ((name (stack-http-server:converter-name converter)))
    (cond ((string= name "int") (%ht "type" "integer"))
          ((string= name "float") (%ht "type" "number"))
          ((string= name "uuid") (%ht "type" "string" "format" "uuid"))
          (t (%ht "type" "string")))))

(defun %schema-properties (schema)
  "SCHEMA → list of (wire-key property-schema required-p), in slot order."
  (let* ((class (stack-schema:schema-of schema))
         (js (rewrite-refs (component-schema schema)))
         (props (gethash "properties" js))
         (required (coerce (or (gethash "required" js) #()) 'list)))
    (stack-schema:finalize-schema class)
    (loop for slot in (stack-schema:schema-slots class)
          for key = (stack-schema:slot-wire-key slot class)
          for prop = (and props (gethash key props))
          when prop
            collect (list key prop (and (member key required :test #'string=) t)))))

(defun %parameter (name in schema required)
  (let ((ht (%ht "name" name "in" in "schema" schema)))
    (setf (gethash "required" ht) (and required t))
    (let ((d (and (hash-table-p schema) (gethash "description" schema))))
      (when d (setf (gethash "description" ht) d)))
    ht))

(defun %path-parameters (template spec)
  (let ((props (and spec (operation-path-schema spec)
                    (%schema-properties (operation-path-schema spec)))))
    (loop for seg in (stack-http-server:parse-route-template template)
          unless (stringp seg)
            collect (let* ((name (stack-http-server:parameter-name seg))
                           (prop (second (assoc name props :test #'string=))))
                      (%parameter name "path"
                                  (or prop (%converter-schema
                                            (stack-http-server:parameter-converter seg)))
                                  t)))))

(defun %query-parameters (spec)
  "The query and header parameters."
  (flet ((parameters (schema in)
           (when schema
             (loop for (key prop required) in (%schema-properties schema)
                   collect (%parameter key in prop required)))))
    (when spec
      (append (parameters (operation-query-schema spec) "query")
              (parameters (operation-header-schema spec) "header")))))

(defun %body-schema (schema)
  "SCHEMA of a body as REQUEST-BODY takes it."
  (if (typep schema 'boxed-schema)
      (gethash "value" (gethash "properties"
                                (rewrite-refs (component-schema (boxed-schema-class schema)))))
      schema))

(defun %spec-response (value)
  (cond ((hash-table-p value) value)
        ((stringp value) (response :description value))
        (t (response :description "Successful Response" :schema value))))

(defun %spec-responses (spec)
  (let ((ht (make-hash-table :test #'equal)))
    (dolist (pair (and spec (operation-responses spec)))
      (setf (gethash (status-key (car pair)) ht) (%spec-response (cdr pair))))
    (when (zerop (hash-table-count ht))
      (setf (gethash "200" ht) (response :description "Successful Response")))
    (when (and spec (or (operation-path-schema spec) (operation-query-schema spec)
                        (operation-header-schema spec) (operation-body-schema spec)))
      (setf (gethash "422" ht)
            (response :description "Validation Error"
                      :schema 'validation-problem
                      :content-type "application/problem+json")))
    ht))

(defun %route-operation-object (template spec)
  (let ((op (operation :operation-id (and spec (operation-id spec))
                       :summary (and spec (operation-summary spec))
                       :description (and spec (operation-description spec))
                       :tags (and spec (operation-tags spec))
                       :request-body (and spec (operation-body-schema spec)
                                          (request-body
                                           :schema (%body-schema (operation-body-schema spec))
                                           :required (operation-body-required spec)))
                       :responses (%spec-responses spec)))
        (params (append (%path-parameters template spec) (%query-parameters spec))))
    (when params
      (setf (gethash "parameters" op) (coerce params 'vector)))
    op))

(defun %spec-schemas (spec)
  "Schema designators SPEC puts in components.schemas."
  (when spec
    (append (let ((body (operation-body-schema spec)))
              (and body (list (if (typep body 'boxed-schema) (boxed-schema-class body) body))))
            (loop for (nil . v) in (operation-responses spec)
                  when (and v (symbolp v)) collect v)
            (when (or (operation-path-schema spec) (operation-query-schema spec)
                      (operation-header-schema spec) (operation-body-schema spec))
              (list 'validation-problem)))))

(defun router-paths (router)
  "→ PATHS (equal hash) and the schema designators the operations use.
Routes that take any method (T) are left out."
  (let ((paths (make-hash-table :test #'equal))
        (schemas '()))
    (stack-http-server:map-routes
     (lambda (route template name)
       (declare (ignore name))
       (let ((methods (stack-http-server:route-methods route))
             (spec (route-operation route)))
         (unless (eq methods t)
           (let* ((key (openapi-template template))
                  (item (or (gethash key paths)
                            (setf (gethash key paths) (make-hash-table :test #'equal)))))
             (dolist (m methods)
               (setf (gethash (stringify-key m) item)
                     (%route-operation-object template spec)))
             (dolist (s (%spec-schemas spec))
               (pushnew s schemas))))))
     router)
    (values paths (nreverse schemas))))
