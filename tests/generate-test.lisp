(in-package #:openapi-protocol/tests)

;;; Generated clients (#15), without a server.

(define-client store
  (:source "fixtures/swagger-petstore.yaml")
  (:prefix "store-"))

(defun %obj (&rest kvs)
  (loop with ht = (make-hash-table :test #'equal)
        for (k v) on kvs by #'cddr
        do (setf (gethash k ht) v)
        finally (return ht)))

(defun %get (instance &rest keys)
  "The JSON value of INSTANCE under KEYS."
  (let ((v (if (hash-table-p instance) instance (dump instance))))
    (dolist (k keys v)
      (setf v (if (stringp k) (gethash k v) (aref v k))))))

(deftest generated-requests
  (flet ((request (client &rest args)
           (apply #'make-api-request client args)))
    (let ((r (request (make-api-client :base-url "http://h/v1/"
                                       :credentials '(("key" . "k 1"))
                                       :headers '(("user-agent" . "me")))
                      '(:operation-id "x" :method :get :path "/a/{b}/c"
                        :parameters ((:name "b" :in :path :style :simple)
                                     (:name "csv" :in :query :style :form)
                                     (:name "obj" :in :query :style :form :explode t)
                                     (:name "deep" :in :query :style :deep-object :explode t)
                                     (:name "sid" :in :cookie :style :form)
                                     (:name "gone" :in :query :style :form :explode t))
                        :security ((("key" :api-key :query "api_key"))))
                      (list "x/y é" '(1 2) (%obj "p" t) (%obj "q" "r") "s" 'unsupplied))))
      (ok (string= "http://h/v1/a/x%2Fy%20%C3%A9/c?csv=1,2&p=true&deep%5Bq%5D=r&api_key=k%201"
                   (api-request-url r)))
      (ok (string= "sid=s" (cdr (assoc "cookie" (api-request-headers r) :test #'string=))))
      (ok (string= "me" (cdr (assoc "user-agent" (api-request-headers r) :test #'string=))))
      (ok (null (search "k%201" (princ-to-string r))) "a credential does not print"))
    (ok (signals (request (make-api-client :base-url "")
                          '(:operation-id "x" :method :get :path "/a"
                            :parameters ((:name "q" :in :query :required t :style :form)))
                          (list 'unsupplied))
                 'missing-argument))
    (ok (signals (request (make-api-client :base-url "")
                          '(:operation-id "x" :method :get :path "/a/{q}"
                            :parameters ((:name "q" :in :path :required t :style :simple)))
                          (list ""))
                 'missing-argument)
        "an empty path argument would name another resource")))

(defun %call-request (path parameters &rest arguments)
  "The request of an operation with PARAMETERS, descriptions as in a generated client."
  (make-api-request (make-api-client :base-url "")
                    (list :operation-id "x" :method :get :path path :parameters parameters)
                    arguments))

(defun %call-header (name request)
  (cdr (assoc name (api-request-headers request) :test #'string=)))

(deftest nil-is-false-only-for-a-boolean
  (let ((api (parse-api (%fixture "parameters.yaml"))))
    (flet ((parameters (id)
             (loop for form in (let ((*package* (find-package '#:openapi-protocol/tests)))
                                 (generate-client (make-instance 'recording-backend) api
                                                  :name 'typed :operations (list id)))
                   when (eq 'defun (first form))
                     return (getf (second (third (second (first (second (fifth form)))))) :parameters))))
      (let ((query (parameters "typedQuery")) (header (parameters "typedHeader")))
        (ok (equal '("s" "i" "b" "a" "nb" "na" "ob" "oa")
                   (mapcar (lambda (p) (getf p :name)) query)))
        (testing "query: nothing for a string, an integer or an array"
          (ok (string= "/q?b=false&nb=false&ob=false"
                       (api-request-url (apply #'%call-request "/q" query (make-list 8))))))
        (testing "header"
          (let ((request (apply #'%call-request "/h" header (make-list 4))))
            (ok (null (%call-header "x-s" request)))
            (ok (null (%call-header "x-i" request)))
            (ok (string= "false" (%call-header "x-b" request)))
            (ok (null (%call-header "x-a" request)))))
        (testing "a path needs its values"
          (dolist (id '("pathString" "pathInteger" "pathArray"))
            (ok (signals (%call-request "/p/{v}" (parameters id) nil) 'missing-argument) id))
          (ok (string= "/p/false"
                       (api-request-url (%call-request "/p/{v}" (parameters "pathBoolean") nil)))))
        (testing "so does a required query parameter"
          (ok (signals (%call-request "/q" '((:name "s" :in :query :style :form :required t)) nil)
                       'missing-argument)))))))

(deftest-parametrize path-styles
    ((style explode value expected)
     ;; RFC 6570, 3.2.5 and 3.2.7
     (:label nil "value" ".value")
     (:label nil '("red" "green" "blue") ".red,green,blue")
     (:label t '("red" "green" "blue") ".red.green.blue")
     (:label nil :keys ".semi,%3B,dot,.,comma,%2C")
     (:label t :keys ".semi=%3B.dot=..comma=%2C")
     (:matrix nil "value" ";v=value")
     (:matrix nil "" ";v")
     (:matrix nil '("red" "green" "blue") ";v=red,green,blue")
     (:matrix t '("red" "green" "blue") ";v=red;v=green;v=blue")
     (:matrix nil :keys ";v=semi,%3B,dot,.,comma,%2C")
     (:matrix t :keys ";semi=%3B;dot=.;comma=%2C")
     (:simple nil '("red" "green" "blue") "red,green,blue")
     (:simple t '("red" "green" "blue") "red,green,blue")
     (:simple nil :keys "semi,%3B,dot,.,comma,%2C")
     (:simple t :keys "semi=%3B,dot=.,comma=%2C"))
  (ok (string= (format nil "/~A/end" expected)
               (api-request-url
                (%call-request "/{v}/end" (list (list :name "v" :in :path :style style :explode explode))
                          (if (eq value :keys)
                              (%obj "semi" ";" "dot" "." "comma" ",")
                              value))))))

(deftest header-values-stay-one-header
  (flet ((send (value)
           (%call-request "/h" '((:name "X-T" :in :header :style :simple)) value)))
    (ok (string= "a b" (%call-header "x-t" (send "a b"))))
    (dolist (code '(13 10 0))
      (ok (signals (send (format nil "a~Cx-evil: 1" (code-char code))) 'openapi-error)
          (format nil "character ~D" code)))
    (ok (signals (send (list "a" (format nil "b~C~Cx-evil: 1" (code-char 13) (code-char 10))))
                 'openapi-error)
        "in an array"))
  (testing "credentials and extra headers too; the message does not hold the value"
    (let* ((secret (format nil "s3cret~Cx-evil: 1" (code-char 10)))
           (operation '(:operation-id "x" :method :get :path "/" :security ((("k" :bearer)))))
           (failure (handler-case
                        (make-api-request (make-api-client :base-url ""
                                                           :credentials (list (cons "k" secret)))
                                          operation '())
                      (openapi-error (e) (princ-to-string e)))))
      (ok (stringp failure))
      (ok (null (search "s3cret" failure)))
      (ok (signals (make-api-request (make-api-client :base-url "") operation '()
                                     :headers (list (cons "x-a" secret)))
                   'openapi-error)))))

(deftest path-arguments-stay-in-their-segment
  (flet ((url (value)
           (api-request-url
            (make-api-request (make-api-client :base-url "http://h")
                              '(:operation-id "x" :method :get :path "/a/{b}/c"
                                :parameters ((:name "b" :in :path :style :simple :required t)))
                              (list value)))))
    (ok (string= "http://h/a/x%2F..%3Fq/c" (url "x/..?q")))
    (ok (signals (url "..") 'openapi-error))
    (ok (signals (url ".") 'openapi-error))))

;;; The generic layer knows no HTTP library: a backend is a class and a method.

(eval-when (:compile-toplevel :load-toplevel :execute) (defclass recording-backend (openapi-backend) ()))

(defvar *calls* nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmethod generate-call ((backend recording-backend) request operation)
    `(progn (push (list ,(operation-id operation) (api-request-method ,request)
                        (api-request-url ,request))
                  *calls*)
       (values 200 '(("content-type" . "application/json")) "{\"id\":1,\"name\":\"n\"}"))))

(define-client recorded
  (:source "fixtures/petstore.yaml")
  (:backend (make-instance 'recording-backend))
  (:prefix "recorded-")
  (:operations "showPetById"))

(deftest another-backend
  (setf *calls* nil)
  (ok (string= "n" (recorded-schemas:name (recorded-show-pet-by-id "7"))))
  (ok (equal '(("showPetById" :get "http://petstore.swagger.io/v1/pets/7")) *calls*))
  (ok (not (fboundp (find-symbol "RECORDED-LIST-PETS" '#:openapi-protocol/tests)))
      ":operations selects"))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defclass answering-backend (openapi-backend) ())
  (defmethod generate-call ((backend answering-backend) request operation)
    (declare (ignore operation))
    `(progn (setf *sent* ,request) (values-list *answer*))))

(defvar *answer* '(200 () nil)
  "Status, headers and body the next call gets.")

(defvar *sent* nil "The last API-REQUEST.")

(define-client answers
  (:source "fixtures/calls.yaml")
  (:backend (make-instance 'answering-backend)))

(deftest header-parameters
  (send-headers :x-text "a b" :x-count 3 :x-list '("p" "q") :x-object (%obj "k" 1 "l" "m"))
  (ok (string= "a b" (%call-header "x-text" *sent*)))
  (ok (string= "3" (%call-header "x-count" *sent*)))
  (ok (string= "p,q" (%call-header "x-list" *sent*)))
  (ok (string= "k=1,l=m" (%call-header "x-object" *sent*)))
  (send-headers :x-text "a")
  (ok (null (%call-header "x-count" *sent*)))
  (send-headers :x-text "a" :extra-headers '(("X-Text" . "mine")))
  (ok (string= "mine" (%call-header "x-text" *sent*)))
  (ok (signals (send-headers) 'missing-argument)))

(deftest form-bodies
  (send-form '(:name "a b&c=é" :size 2 :tags ("x" "y z")))
  (ok (string= "application/x-www-form-urlencoded" (%call-header "content-type" *sent*)))
  (ok (equal '("name=a%20b%26c%3D%C3%A9" "size=2" "tags=x" "tags=y%20z")
             (sort (uiop:split-string (flexi-streams:octets-to-string (api-request-body *sent*)
                                                                      :external-format :utf-8)
                                      :separator "&")
                   #'string<)))
  (ok (signals (send-form '(:size 2)) 'schema-validation-error)))

(deftest basic-and-bearer-credentials
  (flet ((authorization (function &rest credentials)
           (funcall function :client (make-api-client :base-url "" :credentials credentials))
           (%call-header "authorization" *sent*)))
    ;; RFC 7617, 2 and 2.1
    (ok (string= "Basic QWxhZGRpbjpvcGVuIHNlc2FtZQ=="
                 (authorization 'send-basic '("login" . "Aladdin:open sesame"))))
    (ok (string= "Basic dGVzdDoxMjPCow==" (authorization 'send-basic '("login" . "test:123£"))))
    (ok (string= "Bearer t.o-k" (authorization 'send-bearer '("token" . "t.o-k")))
        "the first alternative with a credential")
    (ok (null (authorization 'send-bearer '("login" . "a:b"))))))

(deftest response-selection
  (flet ((answer (status body &optional (type "application/json"))
           (let ((*answer* (list status (list (cons "Content-Type" type)) body)))
             (get-answer))))
    (ok (= 1 (answers-schemas:exact (answer 200 "{\"exact\":1}"))))
    (ok (= 2 (answers-schemas:ranged (answer 201 "{\"ranged\":2}"))) "2XX")
    (ok (= 3 (answers-schemas:other (answer 302 "{\"other\":3}"))) "default")
    (ok (signals (answer 201 "{\"ranged\":\"x\"}") 'api-response-mismatch))
    (ok (= 4 (handler-case (answer 500 "{\"other\":4}")
               (api-server-error (e) (answers-schemas:other (api-response-error-body e))))))
    (testing "the media type of an answer"
      (dolist (type '("Application/JSON ; charset=utf-8" "application/problem+json;a=\"x;y\""
                      "application/json;" "application/json; profile=http://example.com/p"))
        (ok (= 1 (answers-schemas:exact (answer 200 "{\"exact\":1}" type))) type))
      (ok (string= "{}" (answer 200 "{}" "text/plain; x=application/json")))
      (ok (signals (answer 200 "{\"exact\":1}" "no media type") 'api-response-mismatch))
      (ok (string= "{}" (handler-bind ((api-response-mismatch #'continue))
                          (answer 200 "{}" "no media type")))))))

(deftest no-backend
  (let ((*client-backend* nil))
    (ok (signals (generate-client nil (parse-api (%fixture "petstore.yaml")) :name 'p)
                 'no-openapi-backend))))

(deftest swagger-petstore
  (ok (string= "https://petstore3.swagger.io/api/v3" (api-client-base-url *store*)))
  (ok (find-class 'store-schemas:pet))
  (ok (fboundp 'store-find-pets-by-status)))

(defun %generate (generator backend api name)
  "Evaluate the forms for API → the texts of its UNSUPPORTED-FEATURE warnings."
  (let ((*package* (find-package '#:openapi-protocol/tests))
        (*error-output* (make-broadcast-stream))
        (warnings '()))
    (handler-bind ((unsupported-feature (lambda (w)
                                          (push (princ-to-string w) warnings)
                                          (muffle-warning w))))
      (mapc #'eval (funcall generator backend api :name name)))
    (nreverse warnings)))

(deftest-parametrize keywords-beside-a-reference
    ((version name rejected-p) :ids ("3.1" "3.0")
     ("3.1.0" "beside-31" t)
     ("3.0.3" "beside-30" nil))
  (let* ((text (%fixture-text "siblings.yaml"))
         (api (parse-api (concatenate 'string "openapi: " version
                                      (subseq text (position #\Newline text)))))
         (package (string-upcase name)))
    (ok (null (%generate #'generate-client (make-instance 'recording-backend) api name)))
    (ok (null (%generate #'generate-server *server-backend* api name)))
    (let ((app (stack-http-server:router-app
                (funcall (intern (format nil "MAKE-~A-ROUTER" package) '#:openapi-protocol/tests)
                         :add-thing (lambda (env) (declare (ignore env)) '(204 () ())))))
          (client (symbol-value (intern (format nil "*~A*" package)
                                        '#:openapi-protocol/tests))))
      (flet ((client-accepts-p (body)
               (handler-case
                   (progn (funcall (intern "ADD-THING" '#:openapi-protocol/tests) body :client client)
                     t)
                 (schema-validation-error () nil)))
             (server-accepts-p (body)
               (= 204 (first (%request app :post "/things" :body body)))))
        (loop
          for (key value fits) in (list '("n" "abc" nil) '("n" "ab" t)
                                        '("c" "abc" nil) '("c" "" :never)
                                        '("alias" "abc" nil) '("branch" "abc" nil)
                                        (list "named" (%obj "id" 1) nil)
                                        (list "named" (%obj "name" "x") t)
                                        (list "owner" (%obj "id" 1) t))
          for expected = (case fits ((nil) (not rejected-p)) (:never nil) (t t))
          do (ok (eq expected (client-accepts-p (%obj key value))) (format nil "client ~A ~S" key value))
             (ok (eq expected (server-accepts-p (%obj key value)))
                 (format nil "server ~A ~S" key value)))))))

(deftest keywords-beside-a-reference-that-do-not-combine
  (flet ((api (keywords)
           (parse-api (format nil "openapi: 3.1.0
info: {title: t, version: '1'}
paths:
  /a:
    post:
      operationId: addIt
      requestBody:
        content:
          application/json:
            schema:
              type: object
              properties:
                p: {$ref: '#/components/schemas/Pet', ~A}
      responses: {}
components:
  schemas:
    Pet: {type: object, properties: {name: {type: string}}}
" keywords))))
    (let ((warnings (%generate #'generate-client (make-instance 'recording-backend)
                               (api "unevaluatedProperties: false") 'beside-odd)))
      (ok (= 1 (length warnings)))
      (ok (search "unevaluatedProperties" (first warnings))))
    (ok (null (%generate #'generate-client (make-instance 'recording-backend)
                         (api "type: object, nullable: true, description: mine") 'beside-same)))
    (dolist (package '("BESIDE-ODD-SCHEMAS" "BESIDE-SAME-SCHEMAS"))
      (let ((class (find-class (find-symbol "PET" package))))
        (ok (typep (uiop:symbol-call package '#:p
                                     (parse (find-class (find-symbol "ADD-IT-BODY" package))
                                            (%obj "p" (%obj "name" "x"))))
                   class)
            "the value is still an instance of the component's class")))))

(deftest array-or-null-parameters-bind-as-arrays
  (let ((api (parse-api (%fixture "parameters.yaml"))) seen)
    (%generate #'generate-server *server-backend* api 'typed-server)
    (let ((app (stack-http-server:router-app
                (funcall 'make-typed-server-router
                         :typed-query (lambda (env)
                                        (setf seen (dump (bound-query env)))
                                        '(204 () ()))))))
      (flet ((bound (url)
               (setf seen nil)
               (and (= 204 (first (%request app :get url))) seen)))
        (ok (equalp #(1 2) (%get (bound "/q?na=1&na=2") "na")))
        (ok (equalp #(1) (%get (bound "/q?na=1") "na")))
        (ok (equalp #("x") (%get (bound "/q?a=x") "a")))
        (ok (equalp #(1 2) (%get (bound "/q?oa=1&oa=2") "oa")))))))

(deftest api-key-places
  (flet ((security (in)
           (let* ((api (parse-api (%obj "openapi" "3.1.0" "info" (%obj)
                                        "paths" (%obj "/a" (%obj "get" (%obj "operationId" "getA"
                                                                             "responses" (%obj))))
                                        "security" (vector (%obj "k" (vector)))
                                        "components" (%obj "securitySchemes"
                                                           (%obj "k" (apply #'%obj "type" "apiKey"
                                                                            "name" "key" in))))))
                  (warnings (%generate #'generate-client (make-instance 'recording-backend)
                                       api 'keyed)))
             (values (handler-case
                         (progn (setf *calls* nil)
                           (funcall 'get-a :client (make-api-client
                                                    :base-url "" :credentials '(("k" . "v"))))
                           (third (first *calls*)))
                       (error (e) (princ-to-string e)))
                     warnings))))
    (ok (equal '("/a?key=v" nil) (multiple-value-list (security '("in" "query")))))
    (ok (equal '("/a" nil) (multiple-value-list (security '("in" "header")))))
    (ok (equal '("/a" nil) (multiple-value-list (security '("in" "cookie")))))
    (testing "any other place: a warning, and no credential"
      (dolist (in '(("in" "Some Arbitrary Text 42") () ("in" 7)))
        (multiple-value-bind (url warnings) (security in)
          (ok (equal "/a" url))
          (ok (= 1 (length warnings)))))
      (ok (null (find-symbol "SOME ARBITRARY TEXT 42" :keyword)) "no symbol from the text"))))

(deftest server-handler-names
  (let* ((ids '("t" "nil" "list" "&rest" "router" "pi"))
         (paths (apply #'%obj
                       (loop for id in ids for n from 1
                             collect (format nil "/~D" n)
                             collect (%obj "get" (%obj "operationId" id "responses" (%obj))))))
         (api (parse-api (%obj "openapi" "3.1.0" "info" (%obj) "paths" paths))))
    (uiop:with-temporary-file (:pathname p :type "lisp")
      (write-server api p :name "odd" :package "ODD-NAMES")
      (multiple-value-bind (fasl warnings-p failure-p)
          (let ((*error-output* (make-broadcast-stream))
                (*standard-output* (make-broadcast-stream)))
            (compile-file p))
        (unwind-protect
             (progn
               (ok (not warnings-p))
               (ok (not failure-p))
               (load fasl)
               (let ((app (stack-http-server:router-app
                           (apply (find-symbol "MAKE-ODD-ROUTER" "ODD-NAMES")
                                  (loop for key in '(:t :nil :list :rest :router :pi)
                                        for id in ids
                                        collect key
                                        collect (let ((id id))
                                                  (lambda (env) (declare (ignore env))
                                                    (list 200 '() (list id)))))))))
                 (ok (equal ids (loop for n from 1 to (length ids)
                                      collect (first (third (%request app :get (format nil "/~D" n)))))))))
          (when fasl (uiop:delete-file-if-exists fasl)))))))

(deftest schema-package-with-inherited-names
  (let* ((json "{\"$defs\":{\"thing\":{\"type\":\"object\",\"properties\":{\"size\":{\"type\":\"integer\"}}}}}")
         ;; a new name each time: the same text for a known package does nothing
         (name (string (gensym "USES-CL-")))
         (package (make-package name :use '(#:cl))))
    (unwind-protect
         (progn
           (ok (signals (define-api-schemas name json) 'openapi-error))
           (ok (null (find-symbol "THING" package)) "before anything is defined")
           (ok (eq package (handler-bind ((openapi-error #'continue))
                             (define-api-schemas name json))))
           (ok (find-class (find-symbol "THING" package))))
      (delete-package package))))

(deftest schema-names-of-common-lisp
  (let ((json "{\"$defs\":{\"list\":{\"type\":\"object\",\"properties\":{\"log\":{\"type\":\"string\"},\"size\":{\"type\":\"integer\"}}}}}"))
    (flet ((check (package)
             (let ((class (find-symbol "LIST" package))
                   (reader (find-symbol "LOG" package)))
               (ok (eq package (symbol-package class)) "a class of the package's own")
               (ok (eq package (symbol-package reader)) "and a reader")
               (ok (equal "x" (funcall reader (parse (find-class class) (%obj "log" "x"))))))))
      (testing "a package that uses no other"
        (let ((name (string (gensym "OWN-NAMES-"))))
          (unwind-protect (check (define-api-schemas name json))
            (delete-package name))))
      (testing "a package that uses CL: one question, OPENAPI-ERROR, and CONTINUE shadows the names"
        (let* ((name (string (gensym "USES-CL-")))
               (package (make-package name :use '(#:cl)))
               (asked 0))
          (unwind-protect
               (progn
                 (ok (signals (define-api-schemas name json) 'openapi-error))
                 (handler-bind ((error (lambda (c)
                                         (incf asked)
                                         (when (typep c 'openapi-error) (continue c)))))
                   (define-api-schemas name json))
                 (ok (= 1 asked))
                 (check package))
            (delete-package package)))))))

(deftest-parametrize names
    ((id name)
     ("listPets" "list-pets")
     ("getAccount3PIDs" "get-account3-pids")
     ("HTTPServer" "http-server")
     ("logout_all" "logout-all")
     ("m.room.name" "m.room.name")
     ("pets/{id} get" "pets-id-get"))
  (ok (string= name (lisp-name id))))

(deftest name-conflicts
  (let ((api (parse-api "{\"openapi\":\"3.1.0\",\"info\":{},\"paths\":{\"/s\":{\"get\":{\"operationId\":\"search\",\"responses\":{}}}}}")))
    (let ((*package* (find-package '#:openapi-protocol/tests)))
      (ok (signals (generate-client (make-instance 'recording-backend) api :name 'n) 'openapi-error)
          "cl:search is not redefined")
      (ok (generate-client (make-instance 'recording-backend) api :name 'n :prefix "n-")))))

;;; Source files

(deftest written-source-loads
  (uiop:with-temporary-file (:pathname p :type "lisp")
    (write-client (parse-api (%fixture "petstore.yaml")) p
                  :name "pets" :package "WRITTEN-PETS"
                  :backend (make-instance 'recording-backend))
    (let ((text (uiop:read-file-string p :external-format :utf-8)))
      (ok (search "(defun show-pet-by-id (pet-id" text)))
    (let ((fasl (let ((*error-output* (make-broadcast-stream))
                      (*standard-output* (make-broadcast-stream)))
                  (compile-file p))))
      (unwind-protect
           (progn
             (load fasl)
             (setf *calls* nil)
             (let ((pet (uiop:symbol-call '#:written-pets '#:show-pet-by-id "8")))
               (ok (= 1 (%get pet "id"))))
             (ok (equal "http://petstore.swagger.io/v1/pets/8" (third (first *calls*)))))
        (uiop:delete-file-if-exists fasl)))))

(defun %read-source-file (pathname package)
  "The forms of PATHNAME after its defpackage and in-package, read without #. ."
  (with-open-file (in pathname :external-format :utf-8)
    (let ((*package* package) (*read-eval* nil))
      (let ((forms (loop for form = (read in nil in) until (eq form in) collect form)))
        (assert (eq 'defpackage (first (first forms))))
        (assert (eq 'in-package (first (second forms))))
        (cddr forms)))))

(deftest document-text-stays-data-in-written-files
  (let* ((text (format nil "Pets~%(defvar cl-user::*pwned* 'injected)~%#.(error \"read\") | \\ #| \" ;~C~C(x)"
                       (code-char 13) (code-char #x2028)))
         (api (parse-api (%obj "openapi" "3.1.0"
                               "info" (%obj "title" text "version" text)
                               "servers" (vector (%obj "url" text))
                               "paths" (%obj "/a" (%obj "get" (%obj "operationId" text "summary" text
                                                                    "tags" (vector text)
                                                                    "responses" (%obj "200" (%obj "description" text))))))))
         (package (make-package "WRITTEN-DATA" :use '(#:cl))))
    (unwind-protect
         (loop
           for (kind write generate backend)
             in (list (list "client" #'write-client #'generate-client
                            (make-instance 'recording-backend))
                      (list "server" #'write-server #'generate-server *server-backend*))
           do (uiop:with-temporary-file (:pathname p :type "lisp")
                (funcall write api p :name "data" :package "WRITTEN-DATA" :backend backend)
                (ok (equal (let ((*package* package))
                             (funcall generate backend api :name "data"))
                           (handler-case (%read-source-file p package)
                             (error (e) (princ-to-string e))))
                    (format nil "the ~A file holds the generated forms and nothing else" kind))))
      (delete-package package))))

;;; The Matrix client-server API

(defun %matrix (operations &key (kind #'generate-client) (backend *client-backend*))
  "Forms for OPERATIONS (T: all) of the Matrix API → forms, unsupported features."
  (let ((skipped '()))
    (values
     (handler-bind ((unsupported-feature
                      (lambda (w)
                        (push (cons (unsupported-feature-location w)
                                    (unsupported-feature-name w))
                              skipped)
                        (muffle-warning w))))
       (funcall kind backend (parse-api (%fixture "matrix-client-server-v1.20.json"))
                :name 'matrix :prefix "matrix-" :operations operations))
     (reverse skipped))))

(defun %defuns (forms)
  (count 'defun forms :key #'first))

(deftest matrix-client-generates
  (multiple-value-bind (forms skipped) (%matrix t)
    (ok (= 172 (%defuns forms)))
    (ok (null skipped))
    (testing "every form compiles and every schema makes a class"
      (let ((*error-output* (make-broadcast-stream)))
        (dolist (form forms)
          (eval form)))
      (ok (fboundp (find-symbol "MATRIX-SEND-MESSAGE" '#:openapi-protocol/tests))))))

(deftest matrix-events-are-open
  (mapc #'eval (%matrix '("getOneRoomEvent")))
  (let* ((json (decode "{\"type\":\"org.example.poll\",\"event_id\":\"$1\",\"sender\":\"@a:b\",\"room_id\":\"!r:b\",\"origin_server_ts\":1,\"org.example.flag\":false,\"content\":{\"body\":\"hi\",\"org.example.votes\":[1,null,{\"a\":true}]},\"unsigned\":{\"age\":5,\"x\":{}}}"))
         (schema (api-schema "MATRIX-SCHEMAS" "get-one-room-event-response")))
    (ok (%json-equal json (dump-content schema (parse-content schema json))))))
