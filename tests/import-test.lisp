(in-package #:openapi-protocol/tests)

;;; Reading documents (#15): model, references, round trip.

(defun %fixture (name)
  (asdf:system-relative-pathname "openapi-protocol" (format nil "tests/fixtures/~A" name)))

(defun %fixture-text (name)
  (uiop:read-file-string (%fixture name) :external-format :utf-8))

(defun %json-equal (a b)
  (schema-protocol-json:json-equal a b))

(deftest-parametrize parse-petstore
    ((source) :ids ("yaml-file" "json-file" "yaml-text" "json-text" "octets")
     ((%fixture "petstore.yaml"))
     ((%fixture "petstore.json"))
     ((%fixture-text "petstore.yaml"))
     ((%fixture-text "petstore.json"))
     ((encoding-protocol:encode-utf-8 (%fixture-text "petstore.yaml"))))
  (let* ((api (parse-api source))
         (list-pets (find-operation api "listPets"))
         (limit (first (operation-parameters list-pets)))
         (show (find-operation api "showPetById")))
    (ok (string= "Swagger Petstore" (api-title api)))
    (ok (string= "1.0.0" (api-version api)))
    (ok (equal '("http://petstore.swagger.io/v1") (api-servers api)))
    (ok (equal '("listPets" "createPets" "showPetById")
               (mapcar #'operation-id (api-operations api))))
    (ok (eq :get (operation-method list-pets)))
    (ok (string= "/pets/{petId}" (operation-path show)))
    (ok (equal '("limit" :query nil :form t)
               (list (api-parameter-name limit) (api-parameter-in limit)
                     (api-parameter-required-p limit)
                     (api-parameter-style limit) (api-parameter-explode-p limit))))
    (ok (api-parameter-required-p (first (operation-parameters show))))
    (ok (equal '(200 :default)
               (mapcar #'api-response-status (operation-responses show))))
    (ok (equal '("application/json")
               (mapcar #'car (api-response-content
                              (first (operation-responses show))))))))

(deftest parse-streams
  (with-open-file (s (%fixture "petstore.yaml") :external-format :utf-8)
    (ok (= 3 (length (api-operations (parse-api s))))))
  (with-open-file (s (%fixture "petstore.json") :element-type '(unsigned-byte 8))
    (ok (= 3 (length (api-operations (parse-api s)))))))

(deftest parse-references
  (let* ((api (parse-api (%fixture "split/openapi.yaml")))
         (items (find-operation api "listItems"))
         (add (find-operation api "addItem"))
         (get (find-operation api "getItem")))
    (testing "parameters, request bodies, responses and headers"
      (ok (equal '("limit" "tag" "available" "X-Trace")
                 (mapcar #'api-parameter-name (operation-parameters items))))
      (ok (api-body-required-p (operation-request-body add)))
      (ok (string= "Error" (api-response-description
                            (second (operation-responses add)))))
      (ok (string= "Count of all items"
                   (gethash "description"
                            (cdr (assoc "X-Total"
                                        (api-response-headers (first (operation-responses items)))
                                        :test #'string=))))))
    (testing "path level parameters reach each operation"
      (ok (equal '("itemId") (mapcar #'api-parameter-name (operation-parameters get)))))
    (testing "an operation without operationId is named by method and path"
      (ok (find-operation api "get-motd")))
    (testing "status ranges, server variables, security"
      (ok (equal '(204 :4xx) (mapcar #'api-response-status
                                     (operation-responses (find-operation api "deleteItem")))))
      (ok (equal '("http://127.0.0.1:8080/api") (api-servers api)))
      (ok (equal '(("token")) (operation-security items)))
      (ok (null (operation-security (find-operation api "echoShape")))))))

(deftest references-are-offline-and-contained
  (flet ((doc (ref)
           (format nil "openapi: 3.1.0~%info: {title: t, version: '1'}~%paths:~%  /a:~%    get:~%      responses:~%        '200': {$ref: '~A'}~%" ref)))
    (testing "text has no directory, http is not fetched"
      (ok (signals (parse-api (doc "other.yaml#/r")) 'unresolved-reference))
      (ok (signals (parse-api (doc "https://example.com/r.yaml#/r")) 'unresolved-reference))
      (ok (signals (parse-api (doc "#/components/responses/Nope")) 'unresolved-reference)))
    (testing "a file reference stays under the document's directory"
      (uiop:with-temporary-file (:stream s :pathname p :type "yaml")
        (write-string (doc "../../secret.yaml#/r") s)
        :close-stream
        (ok (signals (parse-api p) 'unresolved-reference))))
    (testing "a cycle of references is an error"
      (ok (signals (parse-api (doc "#/paths/~1a/get/responses/200")) 'unresolved-reference)))
    (testing "use-value supplies the node"
      (let ((api (handler-bind ((unresolved-reference
                                  (lambda (c)
                                    (use-value (json-protocol:decode "{\"description\":\"mine\"}") c))))
                   (parse-api (doc "#/components/responses/Nope")))))
        (ok (string= "mine" (api-response-description
                             (first (operation-responses (first (api-operations api)))))))))
    (testing "a resolver function gets the absolute URI"
      (let* (asked
             (api (parse-api (doc "parts/r.yaml#/r")
                             :base-uri "https://example.com/v1/openapi.yaml"
                             :resolver (lambda (uri)
                                         (push uri asked)
                                         (json-protocol:decode "{\"r\":{\"description\":\"far\"}}")))))
        (ok (equal '("https://example.com/v1/parts/r.yaml") asked))
        (ok (string= "far" (api-response-description
                            (first (operation-responses (first (api-operations api)))))))))))

(deftest-parametrize file-references-stay-below-the-root
    ((reference)
     "../petstore.yaml"
     "../../fixtures/petstore.yaml"
     "%2e%2e/petstore.yaml"
     "schemas%2F..%2F..%2Fpetstore.yaml"
     "..%5Cpetstore.yaml"
     "schemas/../../petstore.yaml"
     "file:///C:/Windows/win.ini"
     "/C:/Windows/win.ini"
     "C:/Windows/win.ini"
     "file:///C%3A/Windows/win.ini"
     "file:///etc/hosts"
     "//server/share/petstore.yaml"
     "file:////server/share/petstore.yaml"
     "https://example.com/petstore.yaml")
  (let ((document (json-protocol:decode
                   (format nil "{\"openapi\":\"3.1.0\",\"info\":{},\"paths\":{\"/a\":{\"get\":{\"responses\":{\"200\":{\"$ref\":\"~A#/info\"}}}}}}" reference))))
    (ok (signals (parse-api document :base-uri "file:///openapi.yaml"
                                     :resolver (make-file-resolver (%fixture "split/")))
                 'unresolved-reference))))

(deftest file-references-below-the-root
  (let ((api (parse-api (json-protocol:decode "{\"openapi\":\"3.1.0\",\"info\":{},\"paths\":{\"/a\":{\"get\":{\"responses\":{\"200\":{\"$ref\":\"common.yaml#/Problem\"}}}}}}")
                        :base-uri "file:///openapi.yaml"
                        :resolver (make-file-resolver (%fixture "split/")))))
    (ok (= 1 (length (operation-responses (first (api-operations api))))))))

(deftest-parametrize parse-encode-round-trip
    ((name) :ids ("petstore" "swagger" "split" "matrix")
     ("petstore.yaml")
     ("swagger-petstore.yaml")
     ("split/openapi.yaml")
     ("matrix-client-server-v1.20.json"))
  (let* ((raw (decode (%fixture-text name) :format :auto))
         (api (parse-api (%fixture name))))
    (ok (%json-equal raw (decode (encode api))))
    (ok (%json-equal raw (decode (encode api :format :yaml) :format :yaml)))))

(deftest extensions-are-kept
  (let ((api (parse-api (%fixture "split/openapi.yaml"))))
    (ok (= 60 (gethash "x-cache" (api-source (find-operation api "getItem")))))
    (ok (= 3 (length (gethash "x-top" (api-source api)))))))

(deftest default-operation-ids-are-unique
  (let ((api (parse-api "openapi: 3.1.0
info: {title: t, version: '1'}
paths:
  /pets/{id}: {get: {responses: {}}}
  /pets/id: {get: {responses: {}}}
  /pets-id: {get: {responses: {}}}
  /named: {get: {operationId: get-pets-id-2, responses: {}}}
")))
    (ok (equal '("get-pets-id" "get-pets-id-3" "get-pets-id-4" "get-pets-id-2")
               (mapcar #'operation-id (api-operations api)))
        "nor do they take an id the document gives")
    (ok (string= "/pets/id" (operation-path (find-operation api "get-pets-id-3"))))))

(deftest unsupported-versions
  (ok (signals (parse-api "{\"swagger\":\"2.0\",\"info\":{},\"paths\":{}}")
               'unsupported-openapi-version))
  (ok (signals (parse-api "[1]") 'openapi-error))
  (ok (handler-bind ((unsupported-openapi-version #'continue))
        (parse-api "{\"openapi\":\"4.0.0\",\"info\":{},\"paths\":{}}"))))

(deftest parse-matrix
  (let ((api (parse-api (%fixture "matrix-client-server-v1.20.json"))))
    (ok (string= "v1.20" (api-version api)))
    (ok (= 172 (length (api-operations api))))
    (let ((peek (find-operation api "peekEvents")))
      (ok (string= "/_matrix/client/v3/events" (operation-path peek)))
      (ok (string= "/_matrix/client/v3/events " (operation-path-key peek))
          "the key as the document has it"))
    (ok (= 2 (count-if-not (lambda (o) (string= (operation-path o) (operation-path-key o)))
                           (api-operations api))))))
