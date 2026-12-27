(in-package #:openapi-protocol/tests)

;;; Request binding (#2). The model matches tests/parity/fastapi_gold.py;
;;; tests/fastapi-gold.json holds FastAPI's outcomes for the same requests.

(defschema item ()
  (name string :min-length 1)
  (price number :minimum 0)
  (tags (vector string) :default #()))

(defschema item-path ()
  (item-id integer)
  (:key-style :snake))

(defschema item-query ()
  (q string :optional t)
  (limit integer :minimum 1 :maximum 100 :default 10))

(defschema tag-query ()
  (tag (vector string) :optional t)
  (n integer :optional t))

(defvar *seen* nil "Env the last bound handler got.")

(defun %item-router ()
  (let ((r (stack-http-server:make-router)))
    (add-operation r "/items/{item_id}"
                   (lambda (env) (setf *seen* env) (bound-body env))
                   :method :put :name "update_item" :operation-id "updateItem"
                   :path 'item-path :query 'item-query :body 'item
                   :responses '((200 . item)))
    (add-operation r "/pets/{id:int}"
                   (lambda (env) (setf *seen* env) '(200 (:content-type "text/plain") ("ok")))
                   :name "pets" :query 'tag-query)
    (stack-http-server:add-route r "/health"
                                 (lambda (env) (declare (ignore env))
                                   '(200 (:content-type "text/plain") ("ok"))))
    r))

(defun %request (app method url &key body (content-type "application/json") raw)
  "Call APP with a Clack env. BODY: a JSON value; RAW: octets as they are."
  (let* ((q (position #\? url))
         (octets (or raw (and body (json-protocol:encode-to-octets body))))
         (env (list :request-method method
                    :request-uri url
                    :path-info (subseq url 0 q)
                    :query-string (and q (subseq url (1+ q)))
                    :content-type (and octets content-type)
                    :content-length (and octets (length octets))
                    :raw-body (and octets (flexi-streams:make-in-memory-input-stream octets)))))
    (funcall app env)))

(defun %response-json (res)
  (json-protocol:decode (format nil "~{~A~}" (third res))))

(defun %locs (res)
  "Sorted error locations of a 422 RES, each a list of strings."
  (sort (map 'list (lambda (e) (map 'list #'princ-to-string (gethash "loc" e)))
             (gethash "errors" (%response-json res)))
        #'string< :key (lambda (l) (format nil "~{~A~^/~}" l))))

(defun %gold ()
  (with-open-file (in (asdf:system-relative-pathname "openapi-protocol" "tests/fastapi-gold.json")
                      :element-type '(unsigned-byte 8))
    (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      (json-protocol:decode-octets buf))))

(deftest binding-valid-request
  (%ensure-json)
  (let* ((app (stack-http-server:router-app (%item-router)))
         (res (%request app :put "/items/7?limit=5&q=x"
                        :body (json-protocol:decode "{\"name\":\"pen\",\"price\":1.5}"))))
    (ok (= 200 (first res)))
    (ok (equal "pen" (gethash "name" (%response-json res))))
    (ok (eql 7 (slot-value (bound-path *seen*) 'item-id)))
    (ok (eql 5 (slot-value (bound-query *seen*) 'limit)))
    (ok (equal "x" (slot-value (bound-query *seen*) 'q)))
    (ok (typep (bound-body *seen*) 'item)))
  (let ((res (%request (stack-http-server:router-app (%item-router)) :put "/items/7"
                       :body (json-protocol:decode "{\"name\":\"pen\",\"price\":0}"))))
    (ok (= 200 (first res)))
    (ok (eql 10 (slot-value (bound-query *seen*) 'limit)) "query default")))

(deftest binding-fastapi-parity
  (%ensure-json)
  (let ((app (stack-http-server:router-app (%item-router))))
    (loop for case across (gethash "cases" (%gold))
          for name = (gethash "name" case)
          for body = (gethash "body" case)
          for res = (%request app :put (gethash "url" case)
                              :body (if (eq body :null) nil body))
          do (ok (= (gethash "status" case) (first res))
                 (format nil "~A: status ~A" name (gethash "status" case)))
             (when (= 422 (first res))
               (ok (equal (map 'list (lambda (l) (coerce l 'list)) (gethash "locs" case))
                          (%locs res))
                   (format nil "~A: locations" name))
               (ok (search "application/problem+json" (format nil "~A" (second res))))))))

(deftest binding-problem-body
  (%ensure-json)
  (let* ((app (stack-http-server:router-app (%item-router)))
         (res (%request app :put "/items/7?limit=0" :body (json-protocol:decode "{\"price\":1}")))
         (problem (%response-json res)))
    (ok (= 422 (gethash "status" problem)))
    (ok (equal "about:blank" (gethash "type" problem)))
    (ok (equal "Unprocessable Content" (gethash "title" problem)))
    (ok (= 2 (length (gethash "errors" problem))))
    (ok (some (lambda (e) (nth-value 1 (gethash "input" e))) (gethash "errors" problem))
        "input kept")))

(deftest binding-body-errors
  (%ensure-json)
  (let ((app (stack-http-server:router-app (%item-router))))
    (let ((res (%request app :put "/items/7" :raw (map '(vector (unsigned-byte 8)) #'char-code "{\"name\":"))))
      (ok (= 400 (first res)) "malformed JSON → 400")
      (ok (equal 400 (gethash "status" (%response-json res)))))
    (let ((res (%request app :put "/items/7" :raw (map '(vector (unsigned-byte 8)) #'char-code "name=pen")
                         :content-type "application/x-www-form-urlencoded")))
      (ok (= 415 (first res)) "form body → 415"))
    (let ((res (%request app :put "/items/7" :body #(1 2))))
      (ok (= 422 (first res)) "array body → 422")
      (ok (equal '(("body")) (%locs res))))
    (let ((*max-body-length* 8))
      (ok (= 413 (first (%request app :put "/items/7"
                                  :body (json-protocol:decode "{\"name\":\"pen\",\"price\":1}"))))
          "over the limit → 413"))
    (let ((res (%request app :put "/items/7" :content-type "application/merge-patch+json"
                         :body (json-protocol:decode "{\"name\":\"pen\",\"price\":1}"))))
      (ok (= 200 (first res)) "+json media type accepted"))))

;;; #13: no Content-Length, as in a chunked request.
(deftest binding-body-without-length
  (%ensure-json)
  (let* ((app (stack-http-server:router-app (%item-router)))
         (json (json-protocol:encode-to-octets (json-protocol:decode "{\"name\":\"pen\",\"price\":1}")))
         (size (length json)))
    (flet ((put (octets limit)
             (let ((*max-body-length* limit))
               (first (%request (lambda (env)
                                  (setf (getf env :content-length) nil)
                                  (funcall app env))
                                :put "/items/7" :raw octets)))))
      (ok (= 200 (put json size)) "a body of just the limit")
      (ok (= 200 (put json nil)) "no limit")
      (ok (= 413 (put json (1- size))) "one octet over")
      (ok (= (first (%request app :put "/items/7"))
             (put (make-array 0 :element-type '(unsigned-byte 8)) size))
          "an empty body is no body"))))

(deftest binding-signals-with-restart
  (%ensure-json)
  (let* ((spec (make-operation-spec :query 'item-query))
         (env (list :request-method :get :query-string "limit=0")))
    (ok (signals (bind-request spec env) 'request-validation-error))
    (let ((c (handler-case (bind-request spec env)
               (request-validation-error (e) e))))
      (ok (= 422 (request-error-status c)))
      (ok (equal '("query" "limit")
                 (stack-schema:schema-issue-path (first (request-validation-error-issues c))))))
    (ok (eq :fixed
            (handler-bind ((request-validation-error
                             (lambda (c) (declare (ignore c))
                               (invoke-restart 'use-value '(:query :fixed)))))
              (nth-value 1 (bind-request spec env))))
        "USE-VALUE supplies the bindings")))

(deftest binding-repeated-query-keys
  (%ensure-json)
  (let ((app (stack-http-server:router-app (%item-router))))
    (ok (= 200 (first (%request app :get "/pets/3?tag=a&tag=b&n=1&n=2"))))
    (ok (equalp #("a" "b") (slot-value (bound-query *seen*) 'tag)))
    (ok (eql 2 (slot-value (bound-query *seen*) 'n)) "scalar key: last value")
    (ok (null (bound-path *seen*)))
    (ok (eql 3 (stack-http-server:route-param *seen* :id)))
    (ok (= 422 (first (%request app :get "/pets/3?n=x"))))))

(defun %op (doc path method)
  (gethash method (gethash path (gethash "paths" doc))))

(deftest binding-document
  (%ensure-json)
  (let* ((doc (make-document :title "Items" :router (%item-router)))
         (round (decode (encode doc)))
         (gold (%gold))
         (op (%op round "/items/{item_id}" "put")))
    (ok op "router template → OpenAPI path")
    (ok (search "operationId: updateItem" (encode doc :format :yaml)) "YAML too")
    (ok (equal "updateItem" (gethash "operationId" op)))
    (let ((params (gethash "parameters" op)))
      (ok (= (length (gethash "parameters" gold)) (length params)))
      (loop for g across (gethash "parameters" gold)
            for p = (find (gethash "name" g) params
                          :key (lambda (p) (gethash "name" p)) :test #'equal)
            do (ok p (gethash "name" g))
               (when p
                 (ok (equal (gethash "in" g) (gethash "in" p)))
                 (ok (eq (gethash "required" g) (gethash "required" p))
                     (format nil "~A required" (gethash "name" g)))
                 (ok (equal (gethash "type" g) (gethash "type" (gethash "schema" p))))
                 (ok (equal (let ((m (gethash "minimum" g))) (if (eq m :null) nil m))
                            (gethash "minimum" (gethash "schema" p))))
                 (ok (equal (let ((m (gethash "maximum" g))) (if (eq m :null) nil m))
                            (gethash "maximum" (gethash "schema" p)))))))
    (let ((rb (gethash "requestBody" op)))
      (ok (eq (gethash "requestBodyRequired" gold) (gethash "required" rb)))
      (ok (equal "#/components/schemas/item"
                 (gethash "$ref" (gethash "schema" (gethash "application/json"
                                                            (gethash "content" rb)))))))
    (let ((item (gethash "item" (gethash "schemas" (gethash "components" round))))
          (g (gethash "item" gold)))
      (ok item "body schema in components")
      (ok (equal (coerce (gethash "required" g) 'list)
                 (sort (coerce (gethash "required" item) 'list) #'string<)))
      (ok (equal (coerce (gethash "properties" g) 'list)
                 (sort (loop for k being the hash-keys of (gethash "properties" item) collect k)
                       #'string<)))
      (ok (equalp (component-schema 'item)
                  (gethash "item" (gethash "schemas" (gethash "components" doc))))
          "same schema as COMPONENT-SCHEMA"))
    (ok (equal (coerce (gethash "responses" gold) 'list)
               (sort (loop for k being the hash-keys of (gethash "responses" op) collect k)
                     #'string<)))
    (ok (gethash "validation-problem" (gethash "schemas" (gethash "components" round))))
    (ok (gethash "validation-issue" (gethash "schemas" (gethash "components" round)))
        "nested problem schema hoisted")
    (let* ((pets (%op round "/pets/{id}" "get"))
           (id (find "id" (gethash "parameters" pets)
                     :key (lambda (p) (gethash "name" p)) :test #'equal)))
      (ok (equal "integer" (gethash "type" (gethash "schema" id))) "int converter → integer")
      (ok (eq t (gethash "required" id))))
    (let ((health (%op round "/health" "get")))
      (ok health "plain route listed")
      (ok (gethash "200" (gethash "responses" health)))
      (ok (null (gethash "422" (gethash "responses" health)))))))

;;; #4: detail is the message only; 413 closes the connection.

(deftest problem-detail-is-the-message
  (%ensure-json)
  (let ((app (stack-http-server:router-app (%item-router))))
    (flet ((detail (res) (gethash "detail" (%response-json res))))
      (let ((d (detail (%request app :put "/items/7"
                                 :raw (map '(vector (unsigned-byte 8)) #'char-code "{\"name\":")))))
        (ok (eql 0 (search "request body is not valid JSON" d)) "400: message first")
        (ok (not (search "Bad Request" d)) "400: no title in detail"))
      (let ((d (detail (%request app :put "/items/7"
                                 :raw (map '(vector (unsigned-byte 8)) #'char-code "name=pen")
                                 :content-type "application/x-www-form-urlencoded"))))
        (ok (search "application/x-www-form-urlencoded" d) "415: names the type")
        (ok (not (search "415" d)) "415: no status in detail"))
      (let* ((*max-body-length* 8)
             (res (%request app :put "/items/7"
                            :body (json-protocol:decode "{\"name\":\"pen\",\"price\":1}"))))
        (ok (= 413 (first res)))
        (ok (equal "close" (getf (second res) :connection)) "413: Connection: close")
        (ok (not (search "413" (detail res))) "413: no status in detail"))
      (let ((res (%request app :put "/items/7?limit=0"
                           :body (json-protocol:decode "{\"name\":\"pen\",\"price\":1}"))))
        (ok (= 422 (first res)))
        (ok (equal "request validation failed" (detail res)))
        (ok (null (getf (second res) :connection)) "422 keeps the connection")))))

(deftest binding-malformed-query-is-400
  ;; #34 helper: http-server-protocol QUERY-PARAMS.
  (%ensure-json)
  (let* ((app (stack-http-server:router-app (%item-router)))
         (res (%request app :get "/pets/3?tag=%ZZ")))
    (ok (= 400 (first res)))
    (ok (equal "application/problem+json" (getf (second res) :content-type)))
    (ok (search "query" (gethash "detail" (%response-json res))))
    (ok (= 200 (first (%request app :get "/pets/3?tag=a+b;c"))))
    (ok (equalp #("a b;c") (slot-value (bound-query *seen*) 'tag)) "; is a plain character")))
