(in-package #:openapi-protocol/tests)

;;; The keywords of a component schema are checked in generated code (#26).
;;; Each operation of components.yaml takes one component and answers with it.

(define-client components
  (:source "fixtures/components.yaml")
  (:prefix "send-"))

(define-server components-api
  (:source "fixtures/components.yaml"))

(defvar *component-answer* nil "What every handler answers: a decoded JSON value.")

(defun %components-app ()
  (flet ((answer (env) (declare (ignore env)) *component-answer*))
    (stack-http-server:router-app
     (make-components-api-router
      :multiple #'answer :unique #'answer :all-of #'answer :integer-ref #'answer
      :array-ref #'answer :alias #'answer :item-length #'answer :const-false #'answer
      :any-object #'answer :any-required #'answer :union #'answer
      :untyped-properties #'answer :untyped-required #'answer :untyped-items #'answer
      :type-enum #'answer :type-const #'answer :enum-false #'answer :const-number #'answer
      :required-undeclared #'answer :union-properties #'answer :variant #'answer
      :lisp-names #'answer :unicode #'answer :object-required #'answer
      :items-false #'answer :const-object #'answer))))

(defmacro with-components ((answer) &body body)
  "BODY with the generated server on a free loopback port, answering ANSWER, and *COMPONENTS* pointed at it."
  `(let* ((server (progn
                    ;; the handlers run in other threads: the global value
                    (setf *component-answer* ,answer)
                    (stack-http-server:serve
                     (%components-app) :port 0 :host "127.0.0.1"
                     :backend (http-server-backend-async:make-async-backend))))
          (http-backend-async:*event-backend-maker* #'event-backend-libuv:make-libuv-backend)
          (http-protocol:*http-backend* (http-backend-async:make-async-backend))
          (*components* (make-api-client
                         :base-url (format nil "http://127.0.0.1:~D"
                                           (stack-http-server:server-port server)))))
     (unwind-protect (progn ,@body)
       (stack-http-server:stop server))))

(deftest-parametrize component-keywords
    ((send path good bad)
     :ids ("multipleOf" "uniqueItems" "allOf" "ref-integer" "ref-array" "alias"
           "items-minLength" "const-false" "anyOf-objects" "anyOf-required" "oneOf-discriminator"
           "properties-no-type" "required-no-type" "items-no-type" "enum-beside-type"
           "enum-false" "const-number" "required-undeclared" "properties-beside-oneOf"
           "variant-alone" "lisp-names" "unicode-pattern" "object-required" "items-false"
           "const-object")
     ('send-multiple "/multiple" "{\"v\":4}" "{\"v\":3}")
     ('send-unique "/unique" "{\"v\":[1,2]}" "{\"v\":[1,1]}")
     ('send-all-of "/all-of" "{\"v\":6}" "{\"v\":4}")
     ('send-integer-ref "/integer-ref" "{\"v\":2}" "{\"v\":3}")
     ('send-array-ref "/array-ref" "{\"v\":[\"a\",\"b\"]}" "{\"v\":[\"a\",\"a\"]}")
     ('send-alias "/alias" "{\"v\":4}" "{\"v\":3}")
     ('send-item-length "/item-length" "{\"v\":[\"ab\"]}" "{\"v\":[\"ab\",\"a\"]}")
     ('send-const-false "/const-false" "{\"v\":false}" "{\"v\":true}")
     ('send-any-object "/any-object" "{\"v\":{\"n\":5}}" "{\"v\":{\"n\":3}}")
     ('send-any-required "/any-required" "{\"phone\":\"1\"}" "{\"note\":\"x\"}")
     ('send-union "/union" "{\"kind\":\"cat\",\"lives\":9}" "{\"kind\":\"cat\"}")
     ('send-untyped-properties "/untyped-properties" "{\"v\":{\"a\":1}}" "{\"v\":{\"a\":\"x\"}}")
     ('send-untyped-required "/untyped-required" "{\"v\":{\"a\":1}}" "{\"v\":{\"b\":1}}")
     ('send-untyped-items "/untyped-items" "{\"v\":[1,2]}" "{\"v\":[1,\"x\"]}")
     ('send-type-enum "/type-enum" "{\"v\":1}" "{\"v\":\"x\"}")
     ('send-enum-false "/enum-false" "{\"v\":false}" "{\"v\":true}")
     ('send-const-number "/const-number" "{\"v\":1.0}" "{\"v\":2}")
     ('send-required-undeclared "/required-undeclared" "{\"v\":1,\"w\":2}" "{\"v\":1}")
     ('send-union-properties "/union-properties" "{\"kind\":\"car\",\"wheels\":4}"
      "{\"kind\":\"car\",\"wheels\":0}")
     ('send-variant "/variant" "{\"kind\":\"car\"}" "{\"doors\":4}")
     ('send-lisp-names "/lisp-names" "{\"log\":\"a\",\"list\":[1]}" "{\"log\":\"a\",\"list\":[\"x\"]}")
     ('send-unicode "/unicode" "{\"v\":\"Äb\"}" "{\"v\":\"äb\"}")
     ('send-object-required "/object-required" "{\"v\":{\"a\":1}}" "{\"v\":{\"b\":1}}")
     ('send-items-false "/items-false" "{\"v\":[]}" "{\"v\":[1]}")
     ('send-const-object "/const-object" "{\"v\":{\"a\":1}}" "{\"v\":{\"a\":2}}"))
  (%ensure-json)
  (let ((good (json-protocol:decode good))
        (bad (json-protocol:decode bad)))
    (testing "client"
      (with-components (good)
        (ok (equalp good (dump (funcall send good))) "a good body and answer")
        (ok (signals (funcall send bad) 'schema-validation-error) "a bad body is not sent"))
      (with-components (bad)
        (ok (signals (funcall send good) 'api-response-mismatch) "a bad answer")))
    (testing "server"
      (setf *component-answer* good)
      (let ((app (%components-app)))
        (ok (= 200 (first (%request app :post path :body good))) "a good body")
        (ok (= 422 (first (%request app :post path :body bad))) "a bad body")))))

;;; No value is an integer and "x", so there is no good body for a row above.
(deftest type-beside-const
  (%ensure-json)
  (let ((app (%components-app)))
    (dolist (text '("{\"v\":1}" "{\"v\":\"x\"}"))
      (let ((body (json-protocol:decode text)))
        (with-components (body)
          (ok (signals (send-type-const body) 'schema-validation-error) "is not sent"))
        (ok (= 422 (first (%request app :post "/type-const" :body body))) "422")))))

;;; A \p{…} pattern needs a Unicode backend, which the application loads. This
;;; test system loads cl-stack-unicode (the row "unicode-pattern").

(defmacro without-unicode-backend (&body body)
  "BODY in an image where no Unicode backend is registered."
  `(let ((backends (unicode-protocol:unicode-backends)))
     (unwind-protect
          (let ((unicode-protocol:*unicode-backend* nil))
            (mapc #'unicode-protocol:unregister-unicode-backend backends)
            ,@body)
       (mapc #'unicode-protocol:register-unicode-backend backends))))

(defun %unicode-api ()
  "An API with one operation, POST /name, whose body begins with a capital letter."
  (parse-api "{\"openapi\":\"3.1.0\",\"info\":{\"title\":\"Names\",\"version\":\"1\"},\"paths\":{\"/name\":{\"post\":{\"operationId\":\"name\",\"requestBody\":{\"required\":true,\"content\":{\"application/json\":{\"schema\":{\"$ref\":\"#/components/schemas/Name\"}}}},\"responses\":{\"200\":{\"description\":\"ok\"}}}}},\"components\":{\"schemas\":{\"Name\":{\"type\":\"object\",\"properties\":{\"v\":{\"type\":\"string\",\"pattern\":\"^\\\\p{Lu}\"}}}}}}"))

(defun %name-accepted-p (package text)
  "True when the class NAME of the schema package PACKAGE takes TEXT."
  (handler-case (progn (parse (find-class (find-symbol "NAME" package))
                              (json-protocol:decode (format nil "{\"v\":~S}" text)))
                  t)
    (schema-validation-error () nil)))

(deftest-parametrize unicode-pattern-without-a-backend
    ((macro)
     :ids ("client" "server")
     ('define-client)
     ('define-server))
  (%ensure-json)
  (let* ((*package* (find-package '#:openapi-protocol/tests))
         (name (gensym "NO-UNICODE-"))
         (package (format nil "~A-SCHEMAS" name))
         (form `(,macro ,name (:source (%unicode-api)) (:prefix ,(format nil "~(~A~)-" name)))))
    (when (eq macro 'define-server)
      (setf form (butlast form)))
    (let ((condition (without-unicode-backend
                      (handler-case (progn (eval form) nil)
                        (stack-schema-json:json-schema-unicode-unavailable (c) c)))))
      (ok condition "the macro signals")
      (ok (search "\\p{Lu}" (princ-to-string condition)) "what needs one")
      (ok (search "cl-stack-unicode" (princ-to-string condition)) "what to load"))
    (testing "with a backend the same form works"
      (eval form)
      (ok (%name-accepted-p package "Äb"))
      (ng (%name-accepted-p package "äb")))))

(deftest unicode-pattern-use-value
  (%ensure-json)
  (let ((*package* (find-package '#:openapi-protocol/tests)))
    (without-unicode-backend
     (handler-bind ((stack-schema-json:json-schema-unicode-unavailable
                      (lambda (c) (use-value #'upper-case-p c))))
       (eval '(define-server unicode-use-value (:source (%unicode-api))))))
    (ok (%name-accepted-p "UNICODE-USE-VALUE-SCHEMAS" "Ab"))
    (ng (%name-accepted-p "UNICODE-USE-VALUE-SCHEMAS" "ab"))))

(deftest-parametrize unicode-pattern-in-a-written-file
    ((writer)
     :ids ("client" "server")
     ('write-client)
     ('write-server))
  (%ensure-json)
  (uiop:with-temporary-file (:pathname p :type "lisp")
    ;; a new name each time: the same text for a known package does nothing
    (let ((name (string (gensym "WRITTEN-NAME-"))))
      (without-unicode-backend
        (funcall writer (%unicode-api) p :name name :package name)
        (ok (search "p{Lu}" (uiop:read-file-string p :external-format :utf-8))
            "writing needs no backend: the pattern is in the file")
        (ok (signals (load p) 'stack-schema-json:json-schema-unicode-unavailable) "loading it does")
        (let ((*error-output* (make-broadcast-stream))
              (*standard-output* (make-broadcast-stream)))
          (ok (signals (compile-file p) 'stack-schema-json:json-schema-unicode-unavailable)
              "and compiling it")))
      (load p)
      (ok (%name-accepted-p (format nil "~A-SCHEMAS" name) "Äb"))
      (ng (%name-accepted-p (format nil "~A-SCHEMAS" name) "äb")))))
