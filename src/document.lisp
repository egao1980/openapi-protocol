(in-package #:openapi-protocol)

;;; Document = hash-table (json-protocol mapping). Schemas come from
;;; schema-protocol-json. No second CLOS model layer.

(defun stringify-key (k)
  (cond
    ((stringp k) k)
    ((or (keywordp k) (symbolp k)) (string-downcase (symbol-name k)))
    (t (princ-to-string k))))

(defun %ht (&rest kvs)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr
          when (and k v)
            do (setf (gethash (stringify-key k) ht) v))
    ht))

(defun %key-char-p (char)
  "CHAR may stand in a components key: ^[a-zA-Z0-9._-]+$ (OpenAPI 3.1, 4.8.7)."
  (or (char<= #\a char #\z) (char<= #\A char #\Z) (char<= #\0 char #\9)
      (find char "._-")))

(defun %escape-like-p (name start)
  "NAME at START reads as the start of an escape: _x and four hex digits."
  (and (<= (+ start 6) (length name))
       (char= (char name start) #\_)
       (char= (char name (1+ start)) #\x)
       (loop for i from (+ start 2) below (+ start 6)
             always (digit-char-p (char name i) 16))))

(defun %component-key-string (name)
  "The string NAME as a components key. A character no key may hold becomes
_xHHHH_, its code in hex, as in SQL/XML and .NET XML names; so does a _ that
would read as such an escape. Different names give different keys."
  (when (zerop (length name))
    (error 'openapi-error :message "a component needs a non-empty name"))
  (with-output-to-string (out)
    (loop for char across name
          for i from 0
          do (if (and (%key-char-p char) (not (%escape-like-p name i)))
                 (write-char char out)
                 (format out "_x~4,'0X_" (char-code char))))))

(defun component-key (schema)
  "The key of SCHEMA (a name, a schema-class or an instance) in
components.schemas: its downcased name. OpenAPI allows letters, digits and
`._-` only; any other character is written _xHHHH_ (`%pet` → \"_x0025_pet\")."
  (%component-key-string
   (string-downcase
    (symbol-name
     (cond
       ((symbolp schema) schema)
       ((typep schema 'schema-protocol:schema-class)
        (class-name schema))
       ((typep schema 'schema-protocol:schema-object)
        (class-name (class-of schema)))
       (t (error 'unknown-schema
                 :name schema
                 :message "schema designator must be a name, schema-class, or instance")))))))

(defun schema-ref (schema)
  ;; a component key needs no percent-encoding
  (%ht "$ref" (concatenate 'string "#/components/schemas/" (component-key schema))))

(defun %defs-prefix-p (string)
  (let ((prefix "#/$defs/"))
    (and (stringp string)
         (>= (length string) (length prefix))
         (string= string prefix :end1 (length prefix)))))

(defun %def-token-key (token)
  "The component key of TOKEN, a $defs name inside a $ref: percent-encoded, with
`/` as ~1 and `~` as ~0 (JSON Pointer)."
  (let ((name (quri:url-decode token)))
    (%component-key-string
     (with-output-to-string (out)
       (loop with escape = nil
             for char across name
             do (cond (escape
                       (write-char (if (char= char #\1) #\/ #\~) out)
                       (setf escape nil))
                      ((char= char #\~) (setf escape t))
                      (t (write-char char out))))))))

(defun rewrite-ref-string (string)
  (if (%defs-prefix-p string)
      (let ((end (or (position #\/ string :start 8) (length string))))
        (concatenate 'string "#/components/schemas/"
                     (%def-token-key (subseq string 8 end))
                     (subseq string end)))
      string))

(defun rewrite-refs (node)
  (cond
    ((stringp node)
     (rewrite-ref-string node))
    ((hash-table-p node)
     (maphash (lambda (k v)
                (setf (gethash k node) (rewrite-refs v)))
              node)
     node)
    ((and (vectorp node) (not (stringp node)))
     (map-into node #'rewrite-refs node))
    (t node)))

(defun %emit-json-schema (schema)
  (restart-case
      ;; OpenAPI 3.1 schemas are JSON Schema 2020-12: shared classes in $defs
      (handler-case (schema-protocol-json:emit schema :draft :2020-12)
        (schema-protocol:schema-unknown (e)
          (error 'unknown-schema
                 :name (schema-protocol:schema-unknown-name e)
                 :message (schema-protocol:schema-error-message e))))
    (use-value (value)
      :report "Use a supplied JSON Schema hash-table"
      value)))

(defun component-schema (schema)
  "Emit one schema-protocol model as an OpenAPI component hash (no $schema)."
  (let ((js (%emit-json-schema schema)))
    (unless (hash-table-p js)
      (error 'openapi-error :message "schema emit did not return a hash-table"))
    (remhash "$schema" js)
    js))

(defun %add-component (out key schema)
  "SCHEMA under KEY in OUT. Another schema already there: OPENAPI-ERROR, since a
$ref could not tell the two apart."
  (remhash "$schema" schema)
  (multiple-value-bind (present found) (gethash key out)
    (cond ((not found) (setf (gethash key out) schema))
          ((not (schema-protocol-json:json-equal present schema))
           (cerror "Keep the first one; every reference to the key means it."
                   'openapi-error
                   :message (format nil "two different schemas have the component key ~S; rename one"
                                    key))))))

(defun %merge-defs (out defs)
  (when (hash-table-p defs)
    (maphash (lambda (k v)
               (when (hash-table-p v)
                 (%add-component out (%component-key-string k) v)))
             defs)))

(defun component-schemas (schemas)
  "SCHEMA designators → components.schemas hash. Hoists $defs and rewrites $ref.
Two different schemas with one key (the same name in two packages, or names
that differ in case only) signal OPENAPI-ERROR; CONTINUE keeps the first."
  (let ((out (make-hash-table :test #'equal)))
    (dolist (schema (if (listp schemas) schemas (list schemas)))
      (let* ((js (component-schema schema))
             (defs (gethash "$defs" js)))
        (remhash "$defs" js)
        (%add-component out (component-key schema) js)
        (%merge-defs out defs)))
    (rewrite-refs out)))

(defun status-key (status)
  (cond
    ((stringp status) status)
    ((eq status :default) "default")
    ((integerp status) (princ-to-string status))
    (t (stringify-key status))))

(defun responses (alist)
  (let ((ht (make-hash-table :test #'equal)))
    (dolist (pair alist)
      (setf (gethash (status-key (car pair)) ht)
            (if (consp pair) (cdr pair) pair)))
    ht))

(defun response (&key (description "") schema (content-type "application/json"))
  (let ((ht (%ht "description" description)))
    (when schema
      (setf (gethash "content" ht)
            (%ht content-type (%ht "schema" (if (hash-table-p schema)
                                                schema
                                                (schema-ref schema))))))
    ht))

(defun request-body (&key schema (content-type "application/json") (required t))
  (let ((ht (%ht "content" (%ht content-type
                                (%ht "schema" (if (hash-table-p schema)
                                                  schema
                                                  (schema-ref schema)))))))
    ;; JSON false is NIL; %HT would drop it
    (setf (gethash "required" ht) (and required t))
    ht))

(defun operation (&key operation-id summary description tags request-body responses)
  (let ((ht (%ht "operationId" operation-id
                 "summary" summary
                 "description" description
                 "tags" (and tags (coerce tags 'vector))
                 "requestBody" request-body)))
    (when responses
      (setf (gethash "responses" ht)
            (if (hash-table-p responses)
                responses
                (responses responses))))
    ht))

(defun path-item (&rest ops)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (method op) on ops by #'cddr
          do (setf (gethash (stringify-key method) ht) op))
    ht))

(defun ensure-paths (paths)
  (cond
    ((hash-table-p paths) paths)
    ((listp paths)
     (let ((ht (make-hash-table :test #'equal)))
       (dolist (pair paths)
         (setf (gethash (car pair) ht) (cdr pair)))
       ht))
    (t (error 'openapi-error :message "paths must be a hash-table or alist"))))

(defun make-document (&key (openapi "3.1.0")
                           title (version "0.1.0") description
                           paths schemas router
                           info)
  "ROUTER (http-server-protocol): its routes join PATHS, and the schemas its
operations bind (ADD-OPERATION) join SCHEMAS."
  (when router
    (multiple-value-bind (rpaths rschemas) (router-paths router)
      (let ((merged (if paths (ensure-paths paths) (make-hash-table :test #'equal))))
        (maphash (lambda (k v)
                   (let ((item (gethash k merged)))
                     (if item
                         (maphash (lambda (m op) (setf (gethash m item) op)) v)
                         (setf (gethash k merged) v))))
                 rpaths)
        (setf paths merged))
      (let ((all (if (listp schemas) (copy-list schemas) (list schemas))))
        (dolist (s rschemas) (pushnew s all))
        (setf schemas all))))
  (let ((doc (%ht "openapi" openapi
                  "info" (or info
                             (%ht "title" (or title "API")
                                  "version" version
                                  "description" description)))))
    (when paths
      (setf (gethash "paths" doc) (ensure-paths paths)))
    (when schemas
      (setf (gethash "components" doc)
            (%ht "schemas" (component-schemas schemas))))
    doc))
