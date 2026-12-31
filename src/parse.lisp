(in-package #:openapi-protocol)

;;;; Source → API model (#15). JSON and YAML both go through yaml-protocol.

;;; Resolvers. The protocol is schema-protocol-json's: a function or an object
;;; with a RESOLVE-SCHEMA-URI method, absolute URI → JSON tree or NIL.

(defclass file-resolver (stack-schema-json:schema-resolver)
  ((root :initarg :root :reader file-resolver-root))
  (:documentation "Reads file:///NAME below ROOT, a directory. Anything else,
a path that leaves ROOT included, is not found."))

(defun make-file-resolver (root)
  (make-instance 'file-resolver :root (uiop:ensure-directory-pathname root)))

(defun %contained-path (uri)
  "The path of file:///PATH without its first slash, or NIL when it is not a
plain path below the root."
  (let ((prefix "file:///"))
    (when (uiop:string-prefix-p prefix uri)
      (let ((path (stack-encoding:percent-decode (subseq uri (length prefix)))))
        (unless (or (string= path "")
                    (find-if (lambda (c) (find c '(#\\ #\: #\Nul))) path)
                    (some (lambda (segment) (member segment '("" "." "..") :test #'string=))
                          (uiop:split-string path :separator "/")))
          path)))))

(defmethod stack-schema-json:resolve-schema-uri ((resolver file-resolver) uri)
  (let* ((path (%contained-path uri))
         (file (and path (uiop:file-exists-p
                          (merge-pathnames (uiop:parse-unix-namestring path)
                                           (file-resolver-root resolver))))))
    (and file (%read-document file))))

(defun %read-document (source)
  (etypecase source
    (hash-table source)
    (string (decode source :format :auto))
    (pathname (with-open-file (stream source :element-type '(unsigned-byte 8))
                (%read-document stream)))
    (stream (if (subtypep (stream-element-type source) 'character)
                (decode source :format :auto)
                (%read-document (stack-buffer:read-stream-octets source))))
    (vector (yaml-protocol:decode-octets source))))

;;; Documents. Each is kept as read; the working copy has absolute $refs, so a
;;; schema can move between documents.

(defclass document-set ()
  ((resolver :initarg :resolver :reader document-set-resolver)
   (tables :initform (make-hash-table :test #'equal) :reader document-set-tables
           :documentation "URI without fragment → working copy.")))

(defparameter +name-maps+
  '("properties" "patternProperties" "$defs" "definitions" "dependentSchemas"
    "schemas" "responses" "parameters" "requestBodies" "headers" "securitySchemes"
    "links" "callbacks" "pathItems" "paths" "content" "encoding")
  "Keywords whose object value maps names, not keywords.")

(defparameter +literal-keywords+ '("example" "examples" "default" "enum" "const")
  "Keywords whose value is data, never a schema or a reference.")

(defun %split-reference (reference)
  "→ the part before #, the fragment (\"\" without one)."
  (let ((hash (position #\# reference)))
    (values (subseq reference 0 hash)
            (if hash (subseq reference (1+ hash)) ""))))

(defun %absolute-reference (reference base)
  (multiple-value-bind (document fragment) (%split-reference reference)
    (format nil "~A#~A"
            (if (string= document "")
                base
                (quri:render-uri (quri:merge-uris document base)))
            fragment)))

(defun %mapping-reference (value)
  "A discriminator mapping value: a reference, or a bare component name."
  (if (find-if (lambda (c) (find c "#/.")) value)
      value
      (format nil "#/components/schemas/~A" value)))

(defun %absolute-copy (node base &optional names-p)
  "NODE with every $ref absolute. NAMES-P: the keys of NODE are names."
  (typecase node
    (hash-table
     (let ((copy (make-hash-table :test #'equal :size (max 7 (hash-table-count node)))))
       (maphash
        (lambda (key value)
          (setf (gethash key copy)
                (cond
                  (names-p (%absolute-copy value base))
                  ((and (string= key "$ref") (stringp value))
                   (%absolute-reference value base))
                  ((member key +literal-keywords+ :test #'string=) value)
                  ((and (string= key "mapping") (hash-table-p value))
                   (let ((mapping (make-hash-table :test #'equal)))
                     (maphash (lambda (k v)
                                (setf (gethash k mapping)
                                      (if (stringp v)
                                          (%absolute-reference (%mapping-reference v) base)
                                          v)))
                              value)
                     mapping))
                  (t (%absolute-copy value base
                                     (and (member key +name-maps+ :test #'string=) t))))))
        node)
       copy))
    (string node)
    (vector (map 'vector (lambda (item) (%absolute-copy item base)) node))
    (t node)))

(defun %add-document (documents uri tree)
  (setf (gethash uri (document-set-tables documents)) (%absolute-copy tree uri)))

(defun %document (documents uri)
  "The working copy of the document at URI, or NIL."
  (or (gethash uri (document-set-tables documents))
      (let ((tree (stack-schema-json:resolve-schema-uri
                   (document-set-resolver documents) uri)))
        (and tree (%add-document documents uri tree)))))

(defun %unresolved (reference message &rest args)
  (restart-case (error 'unresolved-reference :reference reference
                                             :message (apply #'format nil message args))
    (use-value (value)
      :report "Use a JSON object in place of the reference."
      value)))

(defun %follow (documents reference)
  "The node the absolute REFERENCE names (it may be a reference itself)."
  (multiple-value-bind (uri fragment) (%split-reference reference)
    (let ((document (%document documents uri)))
      (cond
        ((null document)
         (%unresolved reference "no document ~A (a :resolver supplies other documents)" uri))
        ((string= fragment "") document)
        ((char/= #\/ (char fragment 0))
         (%unresolved reference "only JSON pointers are followed"))
        (t (handler-case
               (json-patch:pointer-get document (stack-encoding:percent-decode fragment))
             (json-patch:json-pointer-error (e)
               (%unresolved reference "~A" e))))))))

(defun %reference (node)
  "The $ref of NODE, or NIL."
  (and (hash-table-p node)
       (let ((reference (gethash "$ref" node)))
         (and (stringp reference) reference))))

(defun %dereference (documents node)
  "NODE, or what its chain of references ends in."
  (loop with seen = '()
        for reference = (%reference node)
        while reference
        do (when (member reference seen :test #'string=)
             (return (%unresolved reference "the reference leads back to itself")))
           (push reference seen)
           (setf node (%follow documents reference))
        finally (return node)))

;;; Objects

(defun %get (node key &optional default)
  "The value of KEY in the JSON object NODE. DEFAULT also when NODE is none."
  (if (hash-table-p node) (gethash key node default) default))

(defun %items (value)
  "A JSON array as a list. Anything else has no items."
  (and (vectorp value) (not (stringp value)) (coerce value 'list)))

(defun %members (value)
  "A JSON object as an alist, in order."
  (and (hash-table-p value)
       (loop for k being the hash-keys of value using (hash-value v) collect (cons k v))))

(defun %content (node)
  (loop for (media-type . media) in (%members (%get node "content"))
        collect (cons media-type (%get media "schema" t))))

(defun %style-keyword (style)
  (cond ((string= style "deepObject") :deep-object)
        ((string= style "spaceDelimited") :space-delimited)
        ((string= style "pipeDelimited") :pipe-delimited)
        (t (intern (string-upcase style) :keyword))))

(defun %parse-parameter (node)
  (let* ((in (cdr (assoc (%get node "in") '(("path" . :path) ("query" . :query)
                                            ("header" . :header) ("cookie" . :cookie))
                         :test #'equal)))
         (name (%get node "name"))
         (style (let ((style (%get node "style")))
                  (cond ((member style '("form" "simple" "label" "matrix" "spaceDelimited"
                                         "pipeDelimited" "deepObject")
                                 :test #'equal)
                         (%style-keyword style))
                        ((member in '(:query :cookie)) :form)
                        (t :simple))))
         (content (first (%content node))))
    (unless (and in (stringp name))
      (error 'openapi-error :message (format nil "parameter ~S in ~S" name (%get node "in"))))
    (make-instance 'api-parameter
                   :source node :name name :in in
                   :required (or (eq in :path) (%get node "required"))
                   :style style
                   :explode (%get node "explode" (eq style :form))
                   :schema (if content (cdr content) (%get node "schema" t))
                   :content-type (car content)
                   :description (%get node "description"))))

(defun %parse-status (key)
  (cond ((string-equal key "default") :default)
        ((and (= 3 (length key)) (every #'digit-char-p key)) (parse-integer key))
        ((and (= 3 (length key)) (find (char key 0) "12345") (string-equal "XX" key :start2 1))
         (nth (- (digit-char-p (char key 0)) 1) '(:1xx :2xx :3xx :4xx :5xx)))
        (t (error 'openapi-error :message (format nil "response status ~S" key)))))

(defun %parse-responses (documents node)
  (loop for (key . value) in (%members node)
        unless (uiop:string-prefix-p "x-" key)
          collect (let ((response (%dereference documents value)))
                    (make-instance
                     'api-response
                     :source response :status (%parse-status key)
                     :description (%get response "description")
                     :headers (loop for (name . header) in (%members (%get response "headers"))
                                    collect (cons name (%dereference documents header)))
                     :content (%content response)))))

(defun %merge-parameters (path-level operation-level)
  "A parameter of the operation replaces the path's of the same name and place."
  (flet ((same (a b)
           (and (string= (api-parameter-name a) (api-parameter-name b))
                (eq (api-parameter-in a) (api-parameter-in b)))))
    (append (remove-if (lambda (p) (member p operation-level :test #'same)) path-level)
            operation-level)))

(defun %parse-security (value)
  (loop for requirement in (%items value)
        collect (mapcar #'car (%members requirement))))

(defparameter +methods+
  '("get" "put" "post" "delete" "options" "head" "patch" "trace"))

(defun %name-operations (operations)
  "Give those of OPERATIONS without an operationId an id no other one has. → OPERATIONS."
  (let ((used (make-hash-table :test #'equal)))
    (dolist (operation operations)
      (when (operation-id operation) (setf (gethash (operation-id operation) used) t)))
    (dolist (operation operations operations)
      (unless (operation-id operation)
        (setf (slot-value operation 'id)
              (%unique-name (lisp-name (format nil "~A ~A" (operation-method operation)
                                               (operation-path operation)))
                            used))))))

(defun %parse-operations (documents root)
  (flet ((parameters (node)
           (mapcar (lambda (p) (%parse-parameter (%dereference documents p)))
                   (%items (%get node "parameters")))))
    (loop
      for (key . value) in (%members (%get root "paths"))
      ;; the Matrix specification tells two operations on one path apart by a
      ;; space at the end
      for path = (string-right-trim " " key)
      for item = (and (uiop:string-prefix-p "/" key) (%dereference documents value))
      for shared = (and item (parameters item))
      nconc
      (loop
        for (method . node) in (%members item)
        when (member method +methods+ :test #'string=)
          collect
          (let ((body (%dereference documents (%get node "requestBody"))))
            (make-instance
             'api-operation
             :source node
             :id (%get node "operationId")
             :method (intern (string-upcase method) :keyword)
             :path path
             :path-key key
             :summary (%get node "summary")
             :description (%get node "description")
             :tags (%items (%get node "tags"))
             :deprecated (%get node "deprecated")
             :parameters (%merge-parameters shared (parameters node))
             :request-body (and body
                                (make-instance 'api-body
                                               :source body
                                               :required (%get body "required")
                                               :content (%content body)))
             :responses (%parse-responses documents (%get node "responses"))
             :security (%parse-security
                        (%get node "security" (%get root "security"))))))
        into operations
      finally (return (%name-operations operations)))))

(defun %server-url (node)
  "The URL of a Server Object with the defaults of its variables."
  (let ((url (or (%get node "url") "/")))
    (loop for (name . variable) in (%members (%get node "variables"))
          for hole = (format nil "{~A}" name)
          for at = (search hole url)
          when at
            do (setf url (format nil "~A~A~A" (subseq url 0 at)
                                 (or (%get variable "default") "")
                                 (subseq url (+ at (length hole))))))
    url))

(defun %check-version (version)
  (unless (and (stringp version)
               (some (lambda (prefix) (uiop:string-prefix-p prefix version))
                     '("3.0" "3.1" "3.2")))
    (cerror "Read it as OpenAPI 3.1." 'unsupported-openapi-version :version version)))

(defun parse-api (source &key base-uri (resolver nil resolver-p))
  "Read an OpenAPI 3.0 / 3.1 document → an API.

SOURCE: JSON or YAML text, octets, a character or binary stream, a pathname,
or a decoded document (hash table).

References are followed offline. A pathname's relative references are read from
its directory and below (MAKE-FILE-RESOLVER for a wider root); for any other
source nothing outside the document is found. RESOLVER, a function or a
schema-protocol-json resolver, takes an absolute URI and returns a decoded
document or NIL; BASE-URI is what relative references are relative to.
A reference to nothing signals UNRESOLVED-REFERENCE, restart USE-VALUE."
  (let* ((tree (%read-document source))
         (base (or base-uri
                   (format nil "file:///~A"
                           (if (pathnamep source)
                               (stack-encoding:percent-encode (file-namestring source))
                               "openapi"))))
         (documents (make-instance
                     'document-set
                     :resolver (cond (resolver-p resolver)
                                     ((pathnamep source)
                                      (make-file-resolver
                                       (uiop:pathname-directory-pathname
                                        (truename source))))
                                     (t (make-instance 'stack-schema-json:offline-resolver))))))
    (unless (hash-table-p tree)
      (error 'openapi-error :message "the document is not a JSON object"))
    (%check-version (or (gethash "openapi" tree) (gethash "swagger" tree)))
    (let* ((root (%add-document documents base tree))
           (info (%get root "info"))
           (components (%get root "components")))
      (make-instance
       'api
       :source tree
       :base-uri base
       :documents documents
       :openapi-version (gethash "openapi" tree)
       :title (%get info "title")
       :version (%get info "version")
       :description (%get info "description")
       :servers (mapcar #'%server-url (%items (%get root "servers")))
       :operations (%parse-operations documents root)
       :schemas (loop for (name) in (%members (%get components "schemas"))
                      collect (cons name (%absolute-reference
                                          (format nil "#/components/schemas/~A" name) base)))
       :security-schemes
       (loop for (name . scheme) in (%members (%get components "securitySchemes"))
             collect (cons name (%dereference documents scheme)))))))

(defun dereference (api node)
  "NODE, a JSON value from API, or what its $ref leads to in the end. References in
the result are absolute. Signals UNRESOLVED-REFERENCE, restart USE-VALUE."
  (let ((reference (%reference node))
        (documents (%api-documents api)))
    (if reference
        (%dereference documents
                      (%follow documents
                               (%absolute-reference reference (api-base-uri api))))
        node)))
