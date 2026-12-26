(in-package #:openapi-protocol/tests)

(defun %ensure-json ()
  (json-backend-jzon:use-jzon-backend))

(deftest emit-object-component
  (%ensure-json)
  (defschema %oa-addr ()
    (city string))
  (defschema %oa-user ()
    (name string :min-length 1)
    (age integer :minimum 0 :optional t)
    (address %oa-addr)
    (:extra :forbid))
  (let* ((schemas (component-schemas '(%oa-user)))
         (user (gethash "_x0025_oa-user" schemas))
         (addr (gethash "_x0025_oa-addr" schemas))
         (props (gethash "properties" user)))
    (ok (hash-table-p user))
    (ok (null (gethash "$schema" user)))
    (ok (null (gethash "$defs" user)))
    (ok (hash-table-p addr))
    (ok (equal "#/components/schemas/_x0025_oa-addr"
               (gethash "$ref" (gethash "address" props))))))

(deftest emit-tagged-discriminator
  (%ensure-json)
  (defschema %oa-shape ()
    (kind keyword)
    (:tag kind))
  (defschema %oa-circ (%oa-shape)
    (kind (eql :circ) :default :circ)
    (r number))
  (defschema %oa-rect (%oa-shape)
    (kind (eql :rect) :default :rect)
    (w number))
  (let* ((schemas (component-schemas '(%oa-shape)))
         (shape (gethash "_x0025_oa-shape" schemas))
         (disc (gethash "discriminator" shape))
         (one-of (gethash "oneOf" shape)))
    (ok (vectorp one-of))
    (ok (equal "kind" (gethash "propertyName" disc)))
    (ok (equal "#/components/schemas/_x0025_oa-circ"
               (gethash "circ" (gethash "mapping" disc))))
    (ok (hash-table-p (gethash "_x0025_oa-circ" schemas)))
    (ok (hash-table-p (gethash "_x0025_oa-rect" schemas)))))

(deftest make-document-paths
  (%ensure-json)
  (defschema %oa-pet ()
    (name string))
  (let* ((op (operation :operation-id "getPet"
                        :responses (list (cons 200 (response :description "ok"
                                                             :schema '%oa-pet)))))
         (doc (make-document :title "Pets"
                             :version "1.0.0"
                             :paths (list (cons "/pets/{id}" (path-item :get op)))
                             :schemas '(%oa-pet)))
         (paths (gethash "paths" doc))
         (get-op (gethash "get" (gethash "/pets/{id}" paths)))
         (resp (gethash "200" (gethash "responses" get-op))))
    (ok (equal "3.1.0" (gethash "openapi" doc)))
    (ok (equal "Pets" (gethash "title" (gethash "info" doc))))
    (ok (equal "getPet" (gethash "operationId" get-op)))
    (ok (equal "#/components/schemas/_x0025_oa-pet"
               (gethash "$ref"
                        (gethash "schema"
                                 (gethash "application/json"
                                          (gethash "content" resp))))))
    (ok (hash-table-p (gethash "_x0025_oa-pet"
                               (gethash "schemas" (gethash "components" doc)))))))

;;; #6: component keys match ^[a-zA-Z0-9._-]+$, and no two names share one.

(defun valid-key-p (key)
  (and (plusp (length key))
       (every (lambda (c) (find c "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._-"))
              key)))

(deftest component-key-is-valid
  (loop for (name key) in '(("PET" "pet") ("ORDER-LINE" "order-line") ("V1.PET_NAME" "v1.pet_name")
                            ("%PET" "_x0025_pet") ("PET*" "pet_x002A_") ("A/B" "a_x002F_b")
                            ("PET NAME" "pet_x0020_name") ("~PET" "_x007E_pet")
                            ("_X0025_PET" "_x005F_x0025_pet") ("FOO_X1" "foo_x1"))
        do (ok (equal key (component-key (make-symbol name))) (format nil "~A → ~A" name key)))
  (ok (equal "caf_x00E9_" (component-key (make-symbol (format nil "CAF~A" (code-char #xC9)))))
      "a letter outside ASCII")
  (ok (signals (component-key (make-symbol "")) 'openapi-error) "no name"))

(deftest component-keys-never-collide
  ;; every name of up to 3 pieces from the alphabet an escape is made of
  (let ((pieces '("" "_" "x" "0025" "%" "_x0025_" "_x005f_" "a"))
        (seen (make-hash-table :test #'equal))
        (clashes '())
        (invalid '()))
    (dolist (a pieces)
      (dolist (b pieces)
        (dolist (c pieces)
          (dolist (d pieces)
            (let ((name (concatenate 'string a b c d)))
              (unless (equal name "")
                (let ((key (component-key (make-symbol name))))
                  (unless (valid-key-p key) (push key invalid))
                  (unless (equal name (setf (gethash key seen) (gethash key seen name)))
                    (push (list name (gethash key seen) key) clashes)))))))))
    (ok (null invalid) (format nil "~D keys, all valid" (hash-table-count seen)))
    (ok (null clashes) (format nil "clashes: ~S" clashes))))

(deftest component-refs-name-their-keys
  (%ensure-json)
  (defschema |OA/PART~1| ()
    (n integer))
  (defschema |OA WHOLE| ()
    (part |OA/PART~1|))
  (let* ((doc (make-document :title "Refs" :schemas '(|OA WHOLE|)))
         (schemas (gethash "schemas" (gethash "components" doc)))
         (ref (gethash "$ref" (gethash "part" (gethash "properties" (gethash "oa_x0020_whole" schemas))))))
    (ok (equal "#/components/schemas/oa_x002F_part_x007E_1" ref))
    (ok (hash-table-p (gethash (subseq ref 21) schemas)))
    (ok (loop for key being the hash-keys of schemas always (valid-key-p key)))))

(deftest component-key-clash-signals
  (%ensure-json)
  (defschema oa-clash ()
    (n integer))
  (defschema |oa-clash| ()
    (s string))
  (defschema oa-clash-user ()
    (c |oa-clash|))
  (ok (signals (component-schemas '(oa-clash |oa-clash|)) 'openapi-error)
      "names that differ in case only")
  (ok (signals (component-schemas '(oa-clash oa-clash-user)) 'openapi-error)
      "one of them nested in another schema")
  (let ((schemas (handler-bind ((openapi-error #'continue))
                   (component-schemas '(oa-clash |oa-clash|)))))
    (ok (gethash "n" (gethash "properties" (gethash "oa-clash" schemas))) "CONTINUE keeps the first"))
  (ok (= 1 (hash-table-count (component-schemas '(oa-clash oa-clash))))
      "the same schema twice is no clash"))

(deftest unknown-schema-signals
  (ok (signals (component-schema '%oa-missing) 'unknown-schema)))

(deftest unknown-schema-use-value
  (let ((fallback (let ((ht (make-hash-table :test #'equal)))
                    (setf (gethash "type" ht) "object")
                    ht)))
    (handler-bind ((unknown-schema
                    (lambda (c)
                      (use-value fallback c))))
      (let ((js (component-schema '%oa-missing)))
        (ok (eq fallback js))
        (ok (equal "object" (gethash "type" js)))))))
