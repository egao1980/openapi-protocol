(in-package #:openapi-protocol)

;;;; Request binding (#2): one declaration per operation.
;;;;
;;;; An OPERATION-SPEC names schema-protocol schemas for the path parameters,
;;;; the query string and the JSON body. ADD-OPERATION puts it in the
;;;; route's properties (:openapi) and wraps the handler: the request is
;;;; coerced and validated before the handler runs, and MAKE-DOCUMENT
;;;; :ROUTER emits the same schemas.
;;;;
;;;; Path and query values are strings on the wire, so they parse with
;;;; :coerce t. The body is JSON and parses strictly (:coerce-body).

(defvar *max-body-length* (* 1024 1024)
  "Largest JSON body BIND-REQUEST reads, in bytes. NIL: no limit.")

(defclass operation-spec ()
  ((path :initarg :path :initform nil :reader operation-path-schema)
   (query :initarg :query :initform nil :reader operation-query-schema)
   (body :initarg :body :initform nil :reader operation-body-schema)
   (body-required :initarg :body-required :initform t
                  :reader operation-body-required)
   (coerce-body :initarg :coerce-body :initform nil
                :reader operation-coerce-body)
   (operation-id :initarg :operation-id :initform nil :reader operation-id)
   (summary :initarg :summary :initform nil :reader operation-summary)
   (description :initarg :description :initform nil :reader operation-description)
   (tags :initarg :tags :initform nil :reader operation-tags)
   (responses :initarg :responses :initform nil :reader operation-responses
              :documentation "Alist status → schema designator, response hash or description string."))
  (:documentation "Schemas and document fields of one operation."))

(defun make-operation-spec (&rest initargs &key path query body body-required
                                                coerce-body operation-id summary
                                                description tags responses)
  (declare (ignore path query body body-required coerce-body operation-id
                   summary description tags responses))
  (apply #'make-instance 'operation-spec initargs))

(defun route-operation (route)
  "The OPERATION-SPEC stored on ROUTE (http-server-protocol), or NIL."
  (getf (stack-http-server:route-properties route) :openapi))

;;; Bound values in the handler env

(defun bound-path (env)
  "Path parameters as an instance of the operation's :path schema."
  (getf env :openapi.path))

(defun bound-query (env)
  "Query parameters as an instance of the operation's :query schema."
  (getf env :openapi.query))

(defun bound-body (env)
  "The JSON body as an instance of the operation's :body schema."
  (getf env :openapi.body))

;;; Issues

(defun %located (location issues)
  (mapcar (lambda (i)
            (stack-schema:make-schema-issue
             :path (cons location (stack-schema:schema-issue-path i))
             :message (stack-schema:schema-issue-message i)
             :value (stack-schema:schema-issue-value i)
             :slot (stack-schema:schema-issue-slot i)))
          issues))

(defun %parse-part (schema location source coerce)
  "→ INSTANCE, ISSUES."
  (handler-case (values (stack-schema:parse schema source :coerce coerce) '())
    (stack-schema:schema-validation-error (e)
      (values nil (%located location (stack-schema:schema-validation-error-issues e))))))

;;; Path

(defun %path-source (env)
  "Router params → equal hash keyed by the template names."
  (let ((route (getf env :route))
        (params (getf env :route.params))
        (ht (make-hash-table :test #'equal)))
    (when (typep route 'stack-http-server:route)
      (dolist (p (stack-http-server:route-parameters route))
        (multiple-value-bind (v found)
            (let ((cell (member (stack-http-server:parameter-key p) params)))
              (values (second cell) (and cell t)))
          (when found
            (setf (gethash (stack-http-server:parameter-name p) ht)
                  (if (stringp v) v (princ-to-string v)))))))
    ht))

;;; Query

(defun %sequence-slot-p (slot)
  (member (stack-schema:type-kind
           (stack-schema:normalize-type-spec (closer-mop:slot-definition-type slot)))
          '(:vector :list :sequence)))

(defun %query-pairs (env)
  (handler-case (stack-http-server:query-params env)
    (stack-http-server:bad-query-string (c)
      (error 'request-error
             :message (format nil "malformed query string: ~A" (stack-http-server:http-server-error-cause c))))))

(defun %query-source (schema env)
  "Query pairs → equal hash. A key of a sequence slot keeps every value
(a vector); any other key keeps the last one."
  (let* ((class (stack-schema:schema-of schema))
         (multi (progn
                  (stack-schema:finalize-schema class)
                  (loop for slot in (stack-schema:schema-slots class)
                        when (%sequence-slot-p slot)
                          collect (stack-schema:slot-wire-key slot class))))
         (ht (make-hash-table :test #'equal)))
    (loop for (k . v) in (%query-pairs env)
          for value = (or v "")
          do (if (member k multi :test #'string=)
                 (push value (gethash k ht))
                 (setf (gethash k ht) value)))
    (dolist (k multi)
      (multiple-value-bind (vs found) (gethash k ht)
        (when found (setf (gethash k ht) (coerce (reverse vs) 'vector)))))
    ht))

;;; Body

(defun %json-media-type-p (content-type)
  (let* ((semi (position #\; content-type))
         (mt (string-trim " " (subseq content-type 0 semi))))
    (or (string-equal mt "application/json")
        (let ((plus (search "+json" mt :from-end t :test #'char-equal)))
          (and plus (= (+ plus 5) (length mt)))))))

(defun %read-body-octets (env)
  "→ the body octets, or NIL when there is none."
  (let ((in (getf env :raw-body))
        (len (getf env :content-length))
        (limit *max-body-length*))
    (when (and len limit (> len limit))
      (error 'request-body-too-large :limit limit))
    (cond
      ((null in) nil)
      ((and len (zerop len)) nil)
      (len
       (let* ((buf (make-array len :element-type '(unsigned-byte 8)))
              (n (read-sequence buf in)))
         (if (< n len) (subseq buf 0 n) buf)))
      (t
       (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                                :adjustable t :fill-pointer 0))
             (chunk (make-array 4096 :element-type '(unsigned-byte 8))))
         (loop for n = (read-sequence chunk in)
               while (plusp n)
               do (loop for i below n do (vector-push-extend (aref chunk i) out))
                  (when (and limit (> (length out) limit))
                    (error 'request-body-too-large :limit limit))
               while (= n (length chunk)))
         (and (plusp (length out)) (coerce out '(simple-array (unsigned-byte 8) (*)))))))))

(defun %decode-body (env)
  "→ the decoded JSON value, or NIL when the request has no body."
  (let ((octets (%read-body-octets env))
        (ct (getf env :content-type)))
    (when octets
      (when (and ct (plusp (length ct)) (not (%json-media-type-p ct)))
        (error 'unsupported-media-type :content-type ct))
      (handler-case (json-protocol:decode-octets octets)
        ((or json-protocol:json-error stack-encoding:encoding-error) (e)
          (error 'request-body-malformed
                 :message (format nil "request body is not valid JSON: ~A" e)))))))

;;; Binding

(defun bind-request (spec env)
  "Coerce and validate ENV against SPEC (an OPERATION-SPEC).
→ PATH, QUERY, BODY (schema instances or NIL).
Issues from every part are collected into one REQUEST-VALIDATION-ERROR;
restart USE-VALUE takes a plist (:path :query :body) to return instead.
Malformed or unreadable bodies signal REQUEST-BODY-MALFORMED,
UNSUPPORTED-MEDIA-TYPE or REQUEST-BODY-TOO-LARGE."
  (let ((issues '()) path query body)
    (flet ((part (schema location source coerce)
             (multiple-value-bind (v is) (%parse-part schema location source coerce)
               (setf issues (append issues is))
               v)))
      (let ((schema (operation-path-schema spec)))
        (when schema
          (setf path (part schema "path" (%path-source env) t))))
      (let ((schema (operation-query-schema spec)))
        (when schema
          (setf query (part schema "query" (%query-source schema env) t))))
      (let ((schema (operation-body-schema spec)))
        (when schema
          (let ((json (%decode-body env)))
            (cond
              ((null json)
               (when (operation-body-required spec)
                 (setf issues (append issues
                                      (list (stack-schema:make-schema-issue
                                             :path (list "body") :message "required"))))))
              ((not (hash-table-p json))
               (setf issues (append issues
                                    (list (stack-schema:make-schema-issue
                                           :path (list "body") :message "expected an object"
                                           :value json)))))
              (t (setf body (part schema "body" json (operation-coerce-body spec)))))))))
    (if issues
        (restart-case (error 'request-validation-error :issues issues)
          (use-value (bindings)
            :report "Use a plist (:path :query :body) as the bound values."
            (values (getf bindings :path) (getf bindings :query) (getf bindings :body))))
        (values path query body))))

;;; Problem responses

(stack-schema:defschema validation-issue ()
  "One failed check. LOC starts with path, query or body (FastAPI shape)."
  (loc (vector (or string integer)) :accessor issue-loc)
  (msg string :accessor issue-msg)
  (input t :optional t :accessor issue-input))

(stack-schema:defschema validation-problem ()
  "RFC 9457 problem details, with the failed checks in ERRORS."
  (type string :accessor problem-type :default "about:blank")
  (title string :accessor problem-title)
  (status integer :accessor problem-status)
  (detail string :optional t :accessor problem-detail)
  (errors (vector validation-issue) :optional t :accessor problem-errors))

(defun %json-scalar-p (v)
  (or (stringp v) (realp v)))

(defun %issue-instance (issue)
  (let ((value (stack-schema:schema-issue-value issue)))
    (apply #'make-instance 'validation-issue
           :loc (map 'vector (lambda (x) (if (integerp x) x (princ-to-string x)))
                     (stack-schema:schema-issue-path issue))
           :msg (or (stack-schema:schema-issue-message issue) "invalid")
           (and (%json-scalar-p value) (list :input value)))))

(defgeneric problem-detail-text (condition)
  (:documentation "The problem+json detail for CONDITION: what went wrong,
without the status and title (those have their own members).  NIL: none.")
  (:method ((c request-error)) (openapi-error-message c))
  (:method ((c unsupported-media-type)) (princ-to-string c))
  (:method ((c request-body-too-large)) (princ-to-string c)))

(defgeneric problem-response (condition)
  (:documentation "CONDITION → Clack response (application/problem+json).
A 413 also says Connection: close: the unread body must not stay on the
connection (#4).")
  (:method ((c request-error))
    (let* ((detail (problem-detail-text c))
           (problem (apply #'make-instance 'validation-problem
                           :title (request-error-title c)
                           :status (request-error-status c)
                           (and detail (list :detail detail)))))
      (%problem-clack-response problem)))
  (:method ((c request-validation-error))
    (let ((problem (make-instance 'validation-problem
                                  :title (request-error-title c)
                                  :status (request-error-status c)
                                  :detail (problem-detail-text c)
                                  :errors (map 'vector #'%issue-instance
                                               (request-validation-error-issues c)))))
      (%problem-clack-response problem))))

(defun %problem-clack-response (problem)
  (list (problem-status problem)
        (list* :content-type "application/problem+json"
               (and (eql 413 (problem-status problem)) (list :connection "close")))
        (list (json-protocol:encode (stack-schema:dump problem)))))

(defun %json-response (value)
  (list 200 (list :content-type "application/json")
        (list (json-protocol:encode value))))

(defun binding-app (spec handler)
  "Clack app: bind ENV against SPEC, then call HANDLER with the env plus
:OPENAPI.PATH / :OPENAPI.QUERY / :OPENAPI.BODY. A request error becomes
its PROBLEM-RESPONSE. A schema instance returned by HANDLER is sent as
JSON (200)."
  (lambda (env)
   (block binding-app-call
    (multiple-value-bind (path query body)
        (handler-case (bind-request spec env)
          (request-error (c)
            (return-from binding-app-call (problem-response c))))
      (let ((result (funcall handler
                             (list* :openapi.path path
                                    :openapi.query query
                                    :openapi.body body
                                    env))))
        (if (and (typep result 'standard-object)
                 (stack-schema:schema-class-p (class-of result)))
            (%json-response (stack-schema:dump result))
            result))))))

(defun add-operation (router template handler
                      &rest spec-args
                      &key name (method :get) properties
                      &allow-other-keys)
  "ADD-ROUTE (http-server-protocol) with request binding. SPEC-ARGS are the
MAKE-OPERATION-SPEC keys (:path :query :body :body-required :coerce-body
:operation-id :summary :description :tags :responses). The spec goes in the
route's properties as :OPENAPI. → the ROUTE."
  (let* ((spec-args (loop for (k v) on spec-args by #'cddr
                          unless (member k '(:name :method :properties))
                            nconc (list k v)))
         (spec (apply #'make-operation-spec spec-args)))
    (stack-http-server:add-route router template (binding-app spec handler)
                                 :name name :method method
                                 :properties (list* :openapi spec properties))))
