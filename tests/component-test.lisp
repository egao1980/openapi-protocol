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
      :any-object #'answer :any-required #'answer :union #'answer))))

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
           "items-minLength" "const-false" "anyOf-objects" "anyOf-required" "oneOf-discriminator")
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
     ('send-union "/union" "{\"kind\":\"cat\",\"lives\":9}" "{\"kind\":\"cat\"}"))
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
