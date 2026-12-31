(in-package #:openapi-protocol)

;;;; API model → Lisp forms, through generic functions on a backend (#15): what
;;;; all generators share, and the client. A client backend needs one method,
;;;; GENERATE-CALL.

(defclass openapi-backend ()
  ()
  (:documentation "Base class of generator targets."))

(defvar *client-backend* nil
  "Backend of DEFINE-CLIENT and WRITE-CLIENT. The system openapi-protocol/client sets it.")

(defclass generation ()
  ((api :initarg :api :reader generation-api)
   (name :initarg :name :reader generation-name)
   (prefix :initarg :prefix :reader generation-prefix)
   (schema-package :initarg :schema-package :reader generation-schema-package)
   (operations :initarg :operations :reader generation-operations)
   (bundle :initarg :bundle :reader generation-bundle)
   (names :initform (make-hash-table :test #'equal) :reader generation-names))
  (:documentation "One run of a generator: what it generates and the names in use."))

(defun %unsupported (operation name &rest args)
  (warn 'unsupported-feature :location (operation-id operation)
                             :name (apply #'format nil name args)))

(defun %select-operations (api ids)
  (if (member ids '(t nil))
      (api-operations api)
      (loop for id in ids
            collect (or (find-operation api id)
                        (error 'openapi-error :message (format nil "no operation ~S" id))))))

(defun %start-generation (backend api &key name (prefix "") schema-package (operations t))
  (unless backend
    (error 'no-openapi-backend))
  (let ((bundle (make-instance 'schema-bundle :api api)))
    (when (member operations '(t nil))
      ;; components first: they keep their plain names
      (loop for (nil . reference) in (api-schemas api)
            do (%normalize-reference bundle reference)))
    (make-instance 'generation
                   :api api :name name :prefix prefix :bundle bundle
                   :schema-package (string (or schema-package (format nil "~:@(~A-schemas~)" name)))
                   :operations (%select-operations api operations))))

;;; Names

(defun %own-symbol (name)
  "NAME in the current package, for a definition. A name the package has from
another one (cl:search) signals."
  (let ((symbol (intern (string-upcase name))))
    (unless (eq (symbol-package symbol) *package*)
      (error 'openapi-error
             :message (format nil "~S would be redefined; give a :prefix" symbol)))
    symbol))

(defun %operation-name (generation operation)
  (%unique-name (format nil "~A~A" (generation-prefix generation)
                        (lisp-name (operation-id operation)))
                (generation-names generation)))

(defun %variable (name used)
  "A symbol to bind for the parameter NAME."
  (let* ((name (%unique-name (lisp-name name) used))
         (symbol (intern (string-upcase name))))
    (if (or (constantp symbol) (boundp symbol))
        (intern (string-upcase (%unique-name (format nil "~A-argument" name) used)))
        symbol)))

(defun %docstring (operation)
  (format nil "~@[~A~%~]~A ~A" (operation-summary operation)
          (operation-method operation) (operation-path operation)))

(defun %hint (operation suffix)
  (format nil "~A-~A" (lisp-name (operation-id operation)) suffix))

(defun %schemas-form (generation)
  "Call it last: the schemas are those the other forms asked for."
  (let ((package (generation-schema-package generation)))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (define-api-schemas ,package
         ,(json-protocol:encode (bundle-document (generation-bundle generation) package))))))

;;; Descriptions

(defun %schema-types (generation schema &optional seen)
  "The JSON types SCHEMA names, behind its references and in the branches of
anyOf, oneOf and allOf."
  (let* ((node (%dereference (%api-documents (generation-api generation)) schema))
         (type (%get node "type")))
    (cond
      ((stringp type) (list type))
      (type (%items type))
      ((member node seen) '())
      (t (loop for key in '("anyOf" "oneOf" "allOf")
               append (loop for branch in (%items (%get node key))
                            append (%schema-types generation branch (cons node seen))))))))

(defun %describe-parameter (generation parameter)
  (let ((types (%schema-types generation (api-parameter-schema parameter))))
    (append (list :name (api-parameter-name parameter) :in (api-parameter-in parameter)
                  :style (api-parameter-style parameter))
            (and (api-parameter-explode-p parameter) '(:explode t))
            (and (api-parameter-required-p parameter) '(:required t))
            (and (member "array" types :test #'equal) '(:array t))
            (and (member "boolean" types :test #'equal) '(:boolean t))
            (and (api-parameter-content-type parameter)
                 (list :content-type (api-parameter-content-type parameter))))))

(defun %pick-media-type (content)
  "The entry a client sends: JSON, else a form, else the first."
  (or (find-if #'%json-media-type-p content :key #'car)
      (assoc "application/x-www-form-urlencoded" content :test #'string-equal)
      (first content)))

(defun %describe-body (generation operation)
  (let ((body (operation-request-body operation)))
    (when body
      (destructuring-bind (&optional (content-type "application/octet-stream") . schema)
          (%pick-media-type (api-body-content body))
        (when (uiop:string-prefix-p "multipart/" content-type)
          (%unsupported operation "~A body: pass it encoded, with its content-type header"
                        content-type))
        (append (list :content-type content-type)
                (and (api-body-required-p body) '(:required t))
                (let ((designator
                        (and (or (%json-media-type-p content-type)
                                 (string-equal content-type "application/x-www-form-urlencoded"))
                             (bundle-schema (generation-bundle generation) schema
                                            (%hint operation "body")))))
                  (and designator (list :schema designator))))))))

(defun %describe-responses (generation operation)
  (let ((successes 0))
    (loop
      for response in (operation-responses operation)
      for status = (api-response-status response)
      for success = (or (and (integerp status) (<= 200 status 299)) (eq status :2xx))
      for hint = (if (and success (= 1 (incf successes)))
                     (%hint operation "response")
                     (%hint operation (format nil "response-~(~A~)" status)))
      collect (cons status
                    (loop for (media-type . schema) in (api-response-content response)
                          collect (cons media-type
                                        (and (%json-media-type-p media-type)
                                             (bundle-schema (generation-bundle generation)
                                                            schema hint))))))))

(defun %describe-scheme (generation operation name)
  (let* ((scheme (cdr (assoc name (api-security-schemes (generation-api generation))
                             :test #'string=)))
         (type (%get scheme "type"))
         (place (cdr (assoc (%get scheme "in")
                            '(("query" . :query) ("header" . :header) ("cookie" . :cookie))
                            :test #'equal))))
    (cond
      ((or (member type '("oauth2" "openIdConnect") :test #'equal)
           (and (equal type "http") (string-equal "bearer" (%get scheme "scheme"))))
       (list name :bearer))
      ((and (equal type "http") (string-equal "basic" (%get scheme "scheme")))
       (list name :basic))
      ((and (equal type "apiKey") place (stringp (%get scheme "name")))
       (list name :api-key place (%get scheme "name")))
      (t (%unsupported operation "security scheme ~A" name) nil))))

(defun %describe-operation (generation operation)
  "What MAKE-API-REQUEST and CALL-API need to know, as a constant."
  (flet ((entry (key value) (and value (list key value))))
    (append (list :operation-id (operation-id operation) :method (operation-method operation)
                  :path (operation-path operation)
                  :schemas (generation-schema-package generation))
            (entry :parameters (mapcar (lambda (p) (%describe-parameter generation p))
                                       (operation-parameters operation)))
            (entry :body (%describe-body generation operation))
            (entry :responses (%describe-responses generation operation))
            (entry :security
                   (loop for names in (operation-security operation)
                         for schemes = (mapcar (lambda (name)
                                                 (%describe-scheme generation operation name))
                                               names)
                         unless (member nil schemes)
                           collect schemes)))))

;;; Client

(defgeneric generate-call (backend request operation)
  (:documentation "A form that sends the API-REQUEST the variable REQUEST holds
and returns three values: the status, the headers (an alist of strings) and the
body (octets, text or NIL). It does not signal for an error status. OPERATION is
the API-OPERATION. The one method a client backend must have."))

(defgeneric generate-client-operation (backend operation generation)
  (:documentation "The definition of the function that calls OPERATION: path
parameters and a required body are its required arguments, the rest keywords."))

(defgeneric generate-client (backend api &key name prefix schema-package operations base-url)
  (:documentation "A list of top-level forms: the schema classes, a variable
*NAME* with an API-CLIENT for the first server of API, and a function per
operation, all in the current package.

PREFIX goes before each function name. SCHEMA-PACKAGE names the package of the
classes, NAME-SCHEMAS by default. OPERATIONS is a list of operation ids, or T.
BASE-URL replaces the document's server. What cannot be generated is a warning,
UNSUPPORTED-FEATURE."))

(defun %client-variable (generation)
  (intern (format nil "*~:@(~A~)*" (generation-name generation))))

(defmethod generate-client-operation ((backend openapi-backend) operation generation)
  (let* ((used (%table "client" t "extra-headers" t "body" t "request" t))
         (parameters (operation-parameters operation))
         (variables (mapcar (lambda (p) (%variable (api-parameter-name p) used)) parameters))
         (body (operation-request-body operation))
         (body-required (and body (api-body-required-p body))))
    (flet ((own (name) (intern name))
           (variables-of (path-p)
             (loop for p in parameters for v in variables
                   when (eq path-p (eq :path (api-parameter-in p))) collect v)))
      (let ((request (own "REQUEST")) (client (own "CLIENT")) (headers (own "EXTRA-HEADERS"))
            (body-variable (own "BODY")))
        `(defun ,(%own-symbol (%operation-name generation operation))
             (,@(variables-of t)
              ,@(and body-required (list body-variable))
              &key ,@(mapcar (lambda (v) `(,v 'unsupplied)) (variables-of nil))
              ,@(and body (not body-required) `((,body-variable 'unsupplied)))
              (,client ,(%client-variable generation)) ,headers)
           ,(%docstring operation)
           (let ((,request (make-api-request ,client
                                             ',(%describe-operation generation operation)
                                             (list ,@variables)
                                             ,@(and body `(:body ,body-variable))
                                             :headers ,headers)))
             (call-api ,request
                       (lambda () ,(generate-call backend request operation)))))))))

(defmethod generate-client (backend api &rest keys
                            &key name prefix schema-package operations base-url)
  (declare (ignore name prefix schema-package operations))
  (let* ((generation (apply #'%start-generation backend api
                            (uiop:remove-plist-key :base-url keys)))
         (functions (mapcar (lambda (operation)
                              (generate-client-operation backend operation generation))
                            (generation-operations generation))))
    (list* (%schemas-form generation)
           `(defvar ,(%client-variable generation)
              (make-api-client :base-url ,(or base-url `',(or (first (api-servers api)) "")))
              ,(format nil "The API-CLIENT of ~A ~A calls." (api-title api) (api-version api)))
           functions)))

;;; Macros

(defun %option (options key &optional default)
  "The single argument of the option KEY."
  (let ((option (assoc key options))) (if option (second option) default)))

(defun %read-source (options)
  "The API of a :source option. A string names a file relative to the file
being compiled or loaded; anything else is evaluated."
  (let* ((form (or (%option options :source)
                   (error 'openapi-error :message "a :source option is required")))
         (source (if (stringp form)
                     (merge-pathnames (uiop:parse-unix-namestring form)
                                      (or *compile-file-truename* *load-truename*
                                          *default-pathname-defaults*))
                     (eval form)))
         (resolver (assoc :resolver options)))
    (cond ((typep source 'api) source)
          (resolver (parse-api source :resolver (eval (second resolver))
                                      :base-uri (%option options :base-uri)))
          (t (parse-api source :base-uri (%option options :base-uri))))))

(defun %expand (generator default-backend name options keys)
  (let ((unknown (set-difference (mapcar #'first options)
                                 (append '(:source :resolver :base-uri :backend) keys))))
    (when unknown
      (error 'openapi-error :message (format nil "unknown option~P ~{~S~^, ~}"
                                             (length unknown) unknown))))
  `(progn
     ,@(apply generator
              (if (assoc :backend options) (eval (%option options :backend)) default-backend)
              (%read-source options)
              :name name
              (loop for key in keys
                    for option = (assoc key options)
                    when option
                      collect key
                      and collect (if (eq key :operations) (rest option) (second option))))
     ',name))

(defmacro define-client (name &body options)
  "Define a client of an OpenAPI document, read at compile time: a function per
operation, the variable *NAME* and the schema classes. See GENERATE-CLIENT.

  (:source \"petstore.yaml\")   ; relative to this file; other forms are evaluated
  (:operations \"listPets\" …)  ; default: all
  (:prefix \"pets-\")  (:schema-package \"PETS\")  (:base-url \"https://…\")
  (:backend form)  (:resolver form)  (:base-uri \"https://…\")"
  (%expand #'generate-client *client-backend* name options
           '(:prefix :schema-package :operations :base-url)))

;;; Source files

(defun %one-line (text)
  "TEXT with a space for each line break and control character: it stays in a comment."
  (substitute-if #\Space
                 (lambda (c)
                   (or (not (graphic-char-p c)) (member (char-code c) '(#x85 #x2028 #x2029))))
                 text))

(defun write-source (forms pathname package-name &key header)
  "Write FORMS, generated with the package PACKAGE-NAME current, to PATHNAME: a
defpackage that exports what they define, then the forms. HEADER goes into a
comment, on one line. → PATHNAME."
  (with-open-file (out pathname :direction :output :if-exists :supersede
                                :external-format :utf-8)
    (let ((*package* (find-package package-name))
          (names (loop for form in forms
                       when (member (first form) '(defun defvar))
                         collect (second form))))
      (with-standard-io-syntax
        (let ((*package* (find-package package-name))
              (*print-case* :downcase) (*print-pretty* t) (*print-readably* nil)
              (*print-right-margin* 100))
          (format out ";;;; ~A~%;;;; Generated by openapi-protocol; do not edit.~2%"
                  (%one-line (or header "")))
          (format out "(defpackage ~S~%  (:use #:cl)~%  (:export~{ ~S~^~%          ~}))~2%"
                  (make-symbol (package-name *package*))
                  (mapcar (lambda (name) (make-symbol (symbol-name name))) names))
          (format out "(in-package ~S)~%" (make-symbol (package-name *package*)))
          (dolist (form forms)
            (terpri out)
            (prin1 form out)
            (terpri out))))))
  pathname)

(defun %write (generator backend api pathname package keys)
  (let* ((name (string-upcase (or package (getf keys :name))))
         (known (find-package name))
         (*package* (or known (make-package name :use '(#:cl)))))
    (unwind-protect
         (write-source (apply generator backend api keys) pathname name
                       :header (format nil "~A ~A" (api-title api) (api-version api)))
      (unless known
        (delete-package (shiftf *package* (find-package '#:cl-user)))))))

(defun write-client (api pathname &rest keys &key (backend *client-backend*) package
                     &allow-other-keys)
  "Write the forms of GENERATE-CLIENT, which gets the other KEYS, to PATHNAME as a
source file for the package PACKAGE (default: the :name)."
  (%write #'generate-client backend api pathname package
          (uiop:remove-plist-keys '(:backend :package) keys)))
