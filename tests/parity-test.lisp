(in-package #:openapi-protocol/tests)

;;; What openapi-core (Python) reads in the same documents. The fixture
;;; openapi-core-gold.json comes from parity/openapi_core_gold.py.

(defun %last-segment (reference)
  (subseq reference (1+ (or (position #\/ reference :from-end t) -1))))

(defun %reduced (node)
  "NODE with each reference as its last segment, as in the fixture."
  (typecase node
    (string node)
    (hash-table
     (let ((out (make-hash-table :test #'equal)))
       (maphash (lambda (key value)
                  (setf (gethash key out)
                        (cond ((and (string= key "$ref") (stringp value))
                               (%last-segment value))
                              ((and (string= key "mapping") (hash-table-p value))
                               (let ((mapping (make-hash-table :test #'equal)))
                                 (maphash (lambda (k v)
                                            (setf (gethash k mapping) (%last-segment v)))
                                          value)
                                 mapping))
                              (t (%reduced value)))))
                node)
       out))
    (vector (map 'vector #'%reduced node))
    (t node)))

(defun %media-types (content)
  (sort (map 'vector #'car content) #'string<))

(defun %read-parameters (operation)
  (sort (map 'vector
             (lambda (p)
               (let ((schema (api-parameter-schema p)))
                 (vector (string-downcase (api-parameter-in p)) (api-parameter-name p)
                         (and (api-parameter-required-p p) t)
                         (string-downcase (api-parameter-style p))
                         (and (api-parameter-explode-p p) t)
                         (if (eq schema t) :null (%reduced schema)))))
             (operation-parameters operation))
        #'string< :key (lambda (p) (format nil "~A ~A" (aref p 0) (aref p 1)))))

(defun %read-responses (operation)
  (let ((out (make-hash-table :test #'equal)))
    (dolist (response (operation-responses operation) out)
      (let ((status (api-response-status response)))
        (setf (gethash (case status
                         (:default "default")
                         (t (princ-to-string status)))
                       out)
              (%media-types (api-response-content response)))))))

(defun %read-references (api)
  "Every reference that can be reached → a list of #(last-segment target)."
  (let ((found '()))
    (labels ((walk (node)
               (typecase node
                 (string)
                 (vector (map nil #'walk node))
                 (hash-table
                  (let ((reference (gethash "$ref" node)))
                    (when (stringp reference)
                      (let* ((target (dereference api node))
                             (entry (vector (%last-segment reference) (%reduced target))))
                        (unless (member entry found :test #'%json-equal)
                          (push entry found)
                          (walk target)))))
                  (maphash (lambda (key value) (declare (ignore key)) (walk value)) node)))))
      (walk (api-source api)))
    found))

(defun %parity (name)
  "Compare the document NAME with the fixture → the number of checks, the
differences as (what where ours theirs)."
  (let* ((gold (gethash name (gethash "documents" (json-protocol:decode
                                                   (%fixture-text "../openapi-core-gold.json")))))
         (api (parse-api (%fixture name)))
         (operations (api-operations api))
         (checks 0)
         (differences '()))
    (flet ((check (what where ours theirs)
             (incf checks)
             (unless (%json-equal ours theirs)
               (push (list what where ours theirs) differences))))
      (check :operation-count name (length operations) (length (gethash "operations" gold)))
      (loop
        for theirs across (gethash "operations" gold)
        for id = (gethash "operationId" theirs)
        for method = (gethash "method" theirs)
        for path = (gethash "path" theirs)
        for ours = (if (stringp id)
                       (find-operation api id)
                       (find-if (lambda (o) (and (string= path (operation-path o))
                                                 (string-equal method (operation-method o))))
                                operations))
        for where = (if (stringp id) id path)
        for body = (and ours (operation-request-body ours))
        do (cond
             ((null ours) (check :operation where nil t))
             (t
              (check :method-and-path where
                     (vector (string-downcase (operation-method ours)) (operation-path ours))
                     (vector method path))
              (check :parameters where (%read-parameters ours) (gethash "parameters" theirs))
              (check :request-body where
                     (if body (%media-types (api-body-content body)) :null)
                     (gethash "requestBody" theirs))
              (check :responses where (%read-responses ours) (gethash "responses" theirs)))))
      (check :schemas name (sort (map 'vector #'car (api-schemas api)) #'string<)
             (gethash "schemas" gold))
      (let ((ours (%read-references api)))
        (loop for theirs across (gethash "references" gold)
              do (check :reference (aref theirs 0)
                        (or (find theirs ours :test #'%json-equal) :null) theirs))
        (check :reference-count name (length ours) (length (gethash "references" gold)))))
    (values checks (nreverse differences))))

(deftest-parametrize parity-with-openapi-core
    ((name known) :ids ("petstore-yaml" "petstore-json" "swagger-petstore" "split" "matrix")
     ("petstore.yaml" '())
     ("petstore.json" '())
     ("swagger-petstore.yaml" '())
     ("split/openapi.yaml" '())
     ;; the specification tells two operations on one path apart by a space at
     ;; the end of the path; we take it off, a request has no such space
     ("matrix-client-server-v1.20.json" '((:method-and-path "peekEvents")
                                          (:method-and-path "inviteUser"))))
  (multiple-value-bind (checks differences) (%parity name)
    (ok (plusp checks))
    (ok (equal known (mapcar (lambda (d) (subseq d 0 2)) differences))
        (format nil "~A: ~D of ~D agree with openapi-core" name
                (- checks (length differences)) checks))))
