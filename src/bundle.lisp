(in-package #:openapi-protocol)

;;;; Schemas of an API → one JSON Schema document whose $defs become
;;;; schema-protocol classes (schema-protocol-json:compile-schema) (#15).
;;;;
;;;; Every object schema gets a name of its own, inline ones included, so each
;;;; has a class. allOf over objects is merged, so a class has all the slots.
;;;; What a class cannot express stays in the document for the validator.

(defclass schema-bundle ()
  ((api :initarg :api :reader bundle-api)
   (references :initform (make-hash-table :test #'equal) :reader bundle-references
               :documentation "Reference URI → schema to put in its place, or :PENDING.")
   (definitions :initform (make-hash-table :test #'equal) :reader bundle-definitions
                :documentation "Name → schema, the $defs.")
   (unions :initform '() :accessor bundle-unions
           :documentation "(name property tag…) for each variant of a tagged union.")
   (names :initform (make-hash-table :test #'equal) :reader bundle-names)))

(defun %bundle-documents (bundle) (%api-documents (bundle-api bundle)))

(defun %schema-3.0-p (bundle)
  (let ((version (api-openapi-version (bundle-api bundle))))
    (and (stringp version) (uiop:string-prefix-p "3.0" version))))

(defun %table (&rest keys-and-values)
  (loop with table = (make-hash-table :test #'equal)
        for (k v) on keys-and-values by #'cddr
        do (setf (gethash k table) v)
        finally (return table)))

(defun %copy-table (table &rest without)
  (let ((copy (make-hash-table :test #'equal)))
    (maphash (lambda (k v)
               (unless (member k without :test #'string=) (setf (gethash k copy) v)))
             table)
    copy))

(defun %definition-reference (name)
  (%table "$ref" (format nil "#/$defs/~A" name)))

;;; OpenAPI 3.0 schemas → JSON Schema 2020-12

(defun %null-alternative (schema)
  (%table "anyOf" (vector schema (%table "type" "null"))))

(defun %convert-3.0 (node)
  (let ((out (%copy-table node "nullable")))
    (loop for (flag bound) in '(("exclusiveMinimum" "minimum") ("exclusiveMaximum" "maximum"))
          do (multiple-value-bind (value found) (gethash flag out)
               (when (and found (not (realp value)))
                 (remhash flag out)
                 (when (and (eq value t) (gethash bound out))
                   (setf (gethash flag out) (gethash bound out))
                   (remhash bound out)))))
    (cond
      ((not (eq t (gethash "nullable" node))) out)
      ((and (stringp (gethash "type" out)) (not (%get out "properties")))
       (setf (gethash "type" out) (vector (gethash "type" out) "null"))
       (when (gethash "enum" out)
         (setf (gethash "enum" out)
               (coerce (adjoin :null (%items (gethash "enum" out))) 'vector)))
       out)
      (t (%null-alternative out)))))

(defun %convert (bundle node)
  "NODE as 2020-12, a nullable object as an alternative of the object and null,
a reference with keywords beside it as allOf of the two."
  (let ((siblings (%reference-siblings bundle node)))
    (cond
      (siblings
       (%table "allOf" (vector siblings (%table "$ref" (%reference node)))))
      ((%schema-3.0-p bundle) (%convert-3.0 node))
      ((and (hash-table-p (gethash "properties" node))
            (= 2 (length (%items (gethash "type" node))))
            (find "object" (gethash "type" node) :test #'equal)
            (find "null" (gethash "type" node) :test #'equal))
       (let ((object (%copy-table node)))
         (setf (gethash "type" object) "object")
         (%null-alternative object)))
      (t node))))

;;; allOf

(defun %annotation-p (key)
  (or (uiop:string-prefix-p "x-" key)
      (member key '("title" "description" "example" "examples" "externalDocs" "xml"
                    "deprecated" "readOnly" "writeOnly" "$comment")
              :test #'string=)))

(defun %annotations-only-p (node)
  (loop for k being the hash-keys of node always (%annotation-p k)))

(defun %any-schema-p (schema)
  (or (eq schema t)
      (and (hash-table-p schema) (%annotations-only-p schema))))

(defun %reference-siblings (bundle node)
  "The keywords beside the $ref of NODE as a schema of their own, or NIL when
none of them says more than the reference. In OpenAPI 3.0 none does."
  (when (and (%reference node) (not (%schema-3.0-p bundle)))
    (let ((siblings (%copy-table node "$ref" "$id" "$anchor" "$schema" "$defs" "definitions"
                                 ;; 3.0's, says nothing in 3.1
                                 "nullable")))
      (unless (%annotations-only-p siblings) siblings))))

(defun %plain-reference (bundle node)
  "NODE, a reference, without the keywords beside it: warns when that loses some."
  (let ((siblings (%reference-siblings bundle node)))
    (when siblings
      (warn 'unsupported-feature
            :location (%reference node)
            :name (format nil "keywords beside a $ref that do not combine with it: ~{~A~^, ~}"
                          (remove-if #'%annotation-p (mapcar #'car (%members siblings))))))
    (%table "$ref" (%reference node))))

(defun %union-properties (a b)
  (let ((out (%copy-table a)))
    (maphash (lambda (k v)
               (multiple-value-bind (old found) (gethash k out)
                 (setf (gethash k out)
                       (cond ((or (not found) (%any-schema-p old)) v)
                             ((or (%any-schema-p v) (stack-schema-json:json-equal old v)) old)
                             (t (%table "allOf" (vector old v)))))))
             b)
    out))

(defun %merge-schemas (parts)
  "One schema equal to allOf PARTS, or NIL when keywords do not combine. Of two
defaults or annotations the first stays."
  (let ((out (make-hash-table :test #'equal)))
    (dolist (part parts out)
      (loop
        for (k . v) in (%members part)
        do (multiple-value-bind (old found) (gethash k out)
             (flet ((tighter (function)
                      (unless (and (realp old) (realp v)) (return-from %merge-schemas nil))
                      (setf (gethash k out) (funcall function old v))))
               (cond
                 ;; these look at the keywords beside them: they do not move
                 ((member k '("additionalProperties" "unevaluatedProperties") :test #'string=)
                  (unless (%any-schema-p v) (return-from %merge-schemas nil)))
                 ((member k '("if" "then" "else" "items" "prefixItems" "unevaluatedItems"
                              "contains" "minContains" "maxContains" "discriminator")
                          :test #'string=)
                  (if (string= k "items")
                      (cond ((not found) (setf (gethash k out) v))
                            ((not (stack-schema-json:json-equal old v))
                             (return-from %merge-schemas nil)))
                      (return-from %merge-schemas nil)))
                 ((not found) (setf (gethash k out) v))
                 ((or (%annotation-p k) (string= k "default")))
                 ((member k '("maxLength" "maximum" "exclusiveMaximum" "maxItems" "maxProperties")
                          :test #'string=)
                  (tighter #'min))
                 ((member k '("minLength" "minimum" "exclusiveMinimum" "minItems" "minProperties")
                          :test #'string=)
                  (tighter #'max))
                 ((string= k "properties")
                  (setf (gethash k out) (%union-properties old v)))
                 ((string= k "required")
                  (setf (gethash k out)
                        (coerce (remove-duplicates (append (%items old) (%items v))
                                                   :test #'equal :from-end t)
                                'vector)))
                 ((not (stack-schema-json:json-equal old v))
                  (return-from %merge-schemas nil)))))))))

(defun %flatten (bundle node &optional seen)
  "NODE without allOf where that can be said in one schema, else NODE.
The result may be a bare reference."
  (let ((branches (and (hash-table-p node)
                       ;; a reference and the keywords beside it are two branches
                       (loop for branch in (%items (gethash "allOf" node))
                             for siblings = (%reference-siblings bundle branch)
                             when siblings collect siblings
                             collect (if siblings (%table "$ref" (%reference branch)) branch)))))
    (if (null branches)
        node
        (let ((rest (%copy-table node "allOf" "discriminator")) (parts '()))
          (dolist (branch branches)
            (let ((target branch))
              (loop for reference = (%reference target)
                    while (and reference (not (%reference-siblings bundle target)))
                    do (when (member reference seen :test #'string=)
                         (return-from %flatten node))
                       (push reference seen)
                       (setf target (%follow (%bundle-documents bundle) reference)))
              (unless (%any-schema-p target)
                (unless (hash-table-p target) (return-from %flatten node))
                (push (cons branch (%flatten bundle (%convert bundle target) seen)) parts))))
          (setf parts (nreverse parts))
          (cond
            ((null parts) rest)
            ((and (null (cdr parts)) (%annotations-only-p rest))
             ;; one real branch: that schema, under its own name if it has one
             (car (first parts)))
            ((some (lambda (part) (%reference (cdr part))) parts) node)
            (t (or (%merge-schemas (cons rest (mapcar #'cdr parts))) node)))))))

(defun %flat (bundle node)
  "NODE, a table, as 2020-12 without allOf where one schema can say it."
  (let ((siblings (%reference-siblings bundle node)))
    (cond
      (siblings
       (let* ((both (%convert bundle node)) (flat (%flatten bundle both))
              (keys (remove-if #'%annotation-p (mapcar #'car (%members siblings)))))
         (cond
           ((eq flat both) (%plain-reference bundle node))
           ;; no second class for a component when they do not change it
           ((and (%class-schema-p flat) (equal keys '("type")))
            (%table "$ref" (%reference node)))
           ((and (%class-schema-p flat) (subsetp keys '("type" "default") :test #'string=))
            (%plain-reference bundle node))
           (t flat))))
      ((%reference node) node)
      (t (%flatten bundle (%convert bundle node))))))

;;; Naming

(defun %tagged-union-p (node)
  (and (hash-table-p (gethash "discriminator" node))
       (let ((variants (or (%items (gethash "oneOf" node)) (%items (gethash "anyOf" node)))))
         (and variants (every #'%reference variants)))))

(defun %class-schema-p (node)
  "NODE describes objects with known properties: it gets a class."
  (or (%tagged-union-p node)
      (let ((properties (gethash "properties" node)))
        (and (hash-table-p properties) (plusp (hash-table-count properties))
             (member (gethash "type" node) '(nil "object") :test #'equal)))))

(defun %define (bundle name node)
  "NODE as the class schema NAME."
  (setf (gethash name (bundle-definitions bundle))
        (%normalize-members bundle node name))
  (%definition-reference name))

(defun %normalize-reference (bundle reference)
  (let ((references (bundle-references bundle)))
    (multiple-value-bind (known found) (gethash reference references)
      (cond
        ((eq known :pending)
         ;; an array of itself and the like: no class to refer to
         (warn 'unsupported-feature :location reference :name "recursive schema without an object")
         t)
        (found known)
        (t
         (let ((target (%follow (%bundle-documents bundle) reference))
               (hint (lisp-name (subseq reference (1+ (position #\/ reference :from-end t))))))
           (setf (gethash reference references) :pending)
           (let ((flat (if (hash-table-p target) (%flat bundle target) target)))
             (if (and (hash-table-p flat) (not (%reference flat)) (%class-schema-p flat))
                 (let ((name (%unique-name hint (bundle-names bundle))))
                   ;; known before its members: they may refer back
                   (setf (gethash reference references) (%definition-reference name))
                   (%define bundle name flat))
                 (setf (gethash reference references)
                       (%normalize bundle flat hint t))))))))))

(defun %normalize (bundle node hint hoist)
  "NODE with references to the bundle's definitions. HOIST: an object schema
becomes a definition named HINT."
  (if (not (hash-table-p node))
      (and node t)
      (let ((flat (%flat bundle node)))
        (cond
          ((%reference flat) (%normalize-reference bundle (%reference flat)))
          ((and hoist (%class-schema-p flat))
           (%define bundle (%unique-name hint (bundle-names bundle)) flat))
          (t (%normalize-members bundle flat hint))))))

(defun %normalize-union (bundle node)
  "The discriminator of NODE. Notes which tags name each variant."
  (let* ((discriminator (gethash "discriminator" node))
         (property (%get discriminator "propertyName"))
         (mapping (%members (%get discriminator "mapping"))))
    (dolist (variant (or (%items (gethash "oneOf" node)) (%items (gethash "anyOf" node))))
      (let* ((reference (%reference variant))
             (target (%get (%normalize-reference bundle reference) "$ref"))
             (tags (or (loop for (tag . to) in mapping
                             when (equal to reference) collect tag)
                       (list (subseq reference (1+ (position #\/ reference :from-end t)))))))
        (when target
          (push (list* (subseq target (length "#/$defs/")) property tags)
                (bundle-unions bundle)))))
    (%table "propertyName" property)))

(defun %normalize-members (bundle node hint)
  (let ((out (make-hash-table :test #'equal)))
    (flet ((each (value function)
             (let ((table (make-hash-table :test #'equal)))
               (loop for (k . v) in (%members value)
                     do (setf (gethash k table) (funcall function k v)))
               table))
           (inline (value) (%normalize bundle value hint nil)))
      (loop
        for (k . v) in (%members node)
        do (cond
             ((or (uiop:string-prefix-p "x-" k)
                  (member k '("example" "examples" "externalDocs" "xml" "$id" "$anchor"
                              "$schema" "$comment" "$defs" "definitions")
                          :test #'string=)))
             ((string= k "properties")
              (setf (gethash k out)
                    (each v (lambda (name schema)
                              (%normalize bundle schema
                                          (format nil "~A-~A" hint (lisp-name name)) t)))))
             ((string= k "items")
              (setf (gethash k out) (%normalize bundle v (format nil "~A-item" hint) t)))
             ((member k '("anyOf" "oneOf") :test #'string=)
              (setf (gethash k out)
                    (coerce (loop with tagged = (%tagged-union-p node)
                                                              for schema in (%items v) for n from 1
                                                              collect (%normalize bundle
                                                                                  ;; the tags belong to the components
                                                                                  (if tagged
                                                                                      (%plain-reference bundle schema)
                                                                                      schema)
                                                                                  (format nil "~A-~D" hint n) t))
                            'vector)))
             ((string= k "discriminator")
              (when (%tagged-union-p node)
                (setf (gethash k out) (%normalize-union bundle node))))
             ((member k '("allOf" "prefixItems") :test #'string=)
              (setf (gethash k out) (map 'vector #'inline (%items v))))
             ((member k '("patternProperties" "dependentSchemas") :test #'string=)
              (setf (gethash k out)
                    (each v (lambda (name schema) (declare (ignore name)) (inline schema)))))
             ((member k '("additionalProperties" "not" "if" "then" "else" "contains"
                          "propertyNames" "unevaluatedProperties" "unevaluatedItems"
                          "contentSchema")
                      :test #'string=)
              (setf (gethash k out) (inline v)))
             (t (setf (gethash k out) v)))))
    out))

;;; Content schemas: a class for objects, a box for any other value

(defun bundle-schema (bundle schema hint)
  "Put SCHEMA (a JSON Schema of the bundle's API) in BUNDLE. → what
API-SCHEMA takes: the name of a class, (:BOXED name) for a value that is not an
object with properties, or NIL when anything goes."
  (let* ((node (%normalize bundle schema hint t))
         (reference (%reference node)))
    (cond
      ((%any-schema-p node) nil)
      (reference (subseq reference (length "#/$defs/")))
      (t (let ((name (%unique-name hint (bundle-names bundle))))
           (setf (gethash name (bundle-definitions bundle))
                 (%table "type" "object"
                         "properties" (%table "value" node)
                         "required" (vector "value")))
           (list :boxed name))))))

(defun %tag-variants (bundle)
  "Let the tag property of each variant take only its tags."
  (loop
    for (name property . tags) in (bundle-unions bundle)
    for properties = (%get (gethash name (bundle-definitions bundle)) "properties")
    for tag = (%get properties property)
    when (and (hash-table-p tag) (not (gethash "const" tag)) (not (gethash "enum" tag)))
      do (let ((tag (%copy-table tag)))
           (setf (gethash "enum" tag) (coerce tags 'vector)
                 (gethash property properties) tag))))

(defun bundle-document (bundle id)
  "The JSON Schema document of BUNDLE, its classes in $defs."
  (%tag-variants bundle)
  (let ((definitions (make-hash-table :test #'equal)))
    ;; COMPILE-SCHEMA makes a variant a subclass when it meets the union first
    (flet ((add (unions-p)
             (loop for (name . node) in (%members (bundle-definitions bundle))
                   when (eq unions-p (and (%get node "discriminator") t))
                     do (setf (gethash name definitions) node))))
      (add t)
      (add nil))
    (%table "$schema" "https://json-schema.org/draft/2020-12/schema"
            "$id" (format nil "urn:openapi:~A" (stack-encoding:percent-encode id))
            "$defs" definitions)))

;;; At load time

(defvar *defined-schemas* (make-hash-table :test #'equal)
  "Package name → the JSON text its classes were made from.")

(defun %shadowing-names (package function)
  "Call FUNCTION, which compiles schemas into PACKAGE. The schema library asks
again for each name that is a symbol of COMMON-LISP: shadow it."
  (let ((outer (find-restart 'continue)))
    (handler-bind ((stack-schema-json:json-schema-error
                     (lambda (condition)
                       ;; the subclasses report other problems, some with a CONTINUE too
                       (let ((restart (find-restart 'continue condition)))
                         (when (and (package-use-list package)
                                    (eq (type-of condition) 'stack-schema-json:json-schema-error)
                                    restart
                                    (not (eq restart outer)))
                           (invoke-restart restart))))))
      (funcall function))))

(defun define-api-schemas (package-name json)
  "Make a class for each definition of the JSON Schema document JSON (text), in
the package PACKAGE-NAME, made when there is none. Class and slot names are
exported. The same text again does nothing.

The names are the document's. A package that uses another one (CL) would give
LIST or TYPE from there a class or a reader: it signals OPENAPI-ERROR, restart
CONTINUE, which shadows the names that are symbols of COMMON-LISP.

A pattern with \\p{…} needs a Unicode backend: without one this signals
STACK-SCHEMA-JSON:JSON-SCHEMA-UNICODE-UNAVAILABLE."
  (let ((package (or (find-package package-name) (make-package package-name :use '()))))
    (unless (equal json (gethash package-name *defined-schemas*))
      (when (package-use-list package)
        (cerror "Define the schemas there all the same; shadow the names that are symbols of COMMON-LISP."
                'openapi-error
                :message (format nil "the schema package ~A uses ~{~A~^, ~}; schema names may be symbols of those"
                                 package-name
                                 (mapcar #'package-name (package-use-list package)))))
      (let ((document (json-protocol:decode json)))
        (%shadowing-names package
                          (lambda ()
                            (stack-schema-json:compile-schema document :name "%document"
                                                                       :package package)))
        (loop for (name) in (%members (%get document "$defs"))
              for class = (find-class (find-symbol (string-upcase name) package))
              do (export (class-name class) package)
                 (dolist (slot (stack-schema:schema-slots class))
                   (let ((slot-name (closer-mop:slot-definition-name slot)))
                     (when (eq package (symbol-package slot-name))
                       (export slot-name package))))))
      (setf (gethash package-name *defined-schemas*) json))
    package))

(defclass boxed-schema ()
  ((class :initarg :class :reader boxed-schema-class))
  (:documentation "A schema for a value that is not an object: CLASS has it in
its one slot, wire key \"value\". Taken where a :body schema is."))

(defun api-schema (package-name designator)
  "What BUNDLE-SCHEMA returned → a schema class, a BOXED-SCHEMA or NIL."
  (flet ((class-named (name)
           (let* ((package (or (find-package package-name)
                               (error 'unknown-schema :name name
                                                      :message (format nil "no package ~A" package-name))))
                  (symbol (find-symbol (string-upcase name) package)))
             (or (and symbol (find-class symbol nil))
                 (error 'unknown-schema :name name)))))
    (etypecase designator
      (null nil)
      (string (class-named designator))
      (cons (make-instance 'boxed-schema :class (class-named (second designator)))))))

(defun %box-slot (class)
  (stack-schema:finalize-schema class)
  (closer-mop:slot-definition-name
   (find "value" (remove-if-not #'stack-schema:slot-wire-p (stack-schema:schema-slots class))
         :key (lambda (slot) (stack-schema:slot-wire-key slot class))
         :test #'string=)))

(defun %call-unboxed (function)
  "Call FUNCTION; issues of a boxed value lose the leading \"value\" of their path."
  (handler-case (funcall function)
    (stack-schema:schema-validation-error (e)
      (error 'stack-schema:schema-validation-error
             :issues (mapcar (lambda (issue)
                               (let ((path (stack-schema:schema-issue-path issue)))
                                 (stack-schema:make-schema-issue
                                  :path (if (equal "value" (first path)) (rest path) path)
                                  :message (stack-schema:schema-issue-message issue)
                                  :value (stack-schema:schema-issue-value issue)
                                  :slot (stack-schema:schema-issue-slot issue))))
                             (stack-schema:schema-validation-error-issues e))))))

(defun parse-content (schema value &key coerce)
  "The JSON VALUE checked against SCHEMA (a class, a BOXED-SCHEMA or NIL: as it
is): an instance, or for a box the value with instances in it. Signals
SCHEMA-VALIDATION-ERROR."
  (typecase schema
    (null value)
    (boxed-schema
     (let ((class (boxed-schema-class schema)))
       (%call-unboxed
        (lambda ()
          (slot-value (stack-schema:parse class (%table "value" value) :coerce coerce)
                      (%box-slot class))))))
    (t (stack-schema:parse schema value :coerce coerce))))

(defun %plist-p (value)
  (and (consp value) (keywordp (first value)) (evenp (length value))))

(defun %json-tree (value)
  "VALUE as PARSE takes it: lists as arrays, instances as objects. A plist stays
one, its keys name slots."
  (cond
    ((typep value 'stack-schema:schema-object) (stack-schema:dump value))
    ((%plist-p value)
     (loop for (k v) on value by #'cddr collect k collect (%json-tree v)))
    ((consp value) (map 'vector #'%json-tree value))
    ((stringp value) value)
    ((vectorp value) (map 'vector #'%json-tree value))
    ((hash-table-p value)
     (let ((table (make-hash-table :test #'equal)))
       (maphash (lambda (k v) (setf (gethash k table) (%json-tree v))) value)
       table))
    (t value)))

(defun dump-content (schema value)
  "VALUE, checked against SCHEMA, as a JSON value. An object may be an instance,
a hash table or a plist (keys name the slots); an array a vector or a list.
Signals SCHEMA-VALIDATION-ERROR."
  (typecase schema
    (null (%json-tree value))
    (boxed-schema
     (%call-unboxed
      (lambda ()
        (gethash "value"
                 (stack-schema:dump
                  (stack-schema:parse (boxed-schema-class schema)
                                      (%table "value" (%json-tree value))))))))
    (t (cond ((typep value 'stack-schema:schema-object)
              (stack-schema:validate schema value)
              (stack-schema:dump value))
             (t (stack-schema:dump (stack-schema:parse schema (%json-tree value))))))))
