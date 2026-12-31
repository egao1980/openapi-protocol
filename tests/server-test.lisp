(in-package #:openapi-protocol/tests)

;;; Generated clients against generated servers (#15), over a real socket.

(define-server library-api
  (:source "fixtures/split/openapi.yaml"))

(define-client library
  (:source "fixtures/split/openapi.yaml"))

(defvar *library-items* nil)

(defvar *library-env* nil "Env the last handler got.")

(defun %problem (status code)
  (json-response (%obj "code" code "message" "no") :status status))

(defun %item-id (env)
  (gethash "itemId" (dump (bound-path env))))

(defun %library-router ()
  (make-library-api-router
   :list-items (lambda (env)
                 (setf *library-env* env)
                 (coerce (reverse *library-items*) 'vector))
   :add-item (lambda (env)
               (let ((new (dump (bound-body env))))
                 (if (find (gethash "title" new) *library-items*
                           :key (lambda (i) (gethash "title" i)) :test #'equal)
                     (%problem 409 "duplicate")
                     (progn
                       (setf (gethash "id" new) (1+ (length *library-items*)))
                       (push new *library-items*)
                       (json-response new :status 201)))))
   :get-item (lambda (env)
               (or (find (%item-id env) *library-items* :key (lambda (i) (gethash "id" i)))
                   (%problem 404 "missing")))
   :delete-item (lambda (env)
                  (if (= 13 (%item-id env))
                      (list 200 '(:content-type "application/json") '("{oops"))
                      (list 204 nil nil)))
   :put-cover (lambda (env)
                (json-response (length (stack-http-server:request-body-octets env))))
   :echo-shape #'bound-body
   ;; get-motd stays open: 501
   ))

(defmacro with-library ((&key (items nil)) &body body)
  "BODY with the generated server on a free loopback port and *LIBRARY* pointed at it."
  `(let* ((server (progn
                    ;; the handlers run in other threads: the global value
                    (setf *library-items* ,items)
                    (stack-http-server:serve
                     (stack-http-server:router-app (%library-router))
                     :port 0 :host "127.0.0.1"
                     :backend (http-server-backend-async:make-async-backend))))
          (http-backend-async:*event-backend-maker* #'event-backend-libuv:make-libuv-backend)
          (http-protocol:*http-backend* (http-backend-async:make-async-backend))
          (*library* (make-api-client
                      :base-url (format nil "http://127.0.0.1:~D"
                                        (stack-http-server:server-port server))
                      :credentials '(("token" . "s3cret")))))
     (unwind-protect (progn ,@body)
       (stack-http-server:stop server))))

(deftest live-round-trip
  (with-library ()
    (testing "a body from a plist, the answer an instance of the component's class"
      (multiple-value-bind (item status)
          (add-item '(:title "SICP" :author (:name "Abelson") :tags ("lisp" "mit")))
        (ok (= 201 status))
        (ok (typep item 'library-schemas:item))
        (ok (= 1 (library-schemas:id item)))
        (ok (string= "Abelson" (%get item "author" "name")))
        (ok (equalp #("lisp" "mit") (%get item "tags")))))
    (testing "path argument"
      (ok (string= "SICP" (library-schemas:title (get-item 1)))))
    (testing "query arguments, a header, credentials, an array answer"
      (let ((items (list-items :limit 5 :tag '("a b" "c&d") :available nil :x-trace "t-1")))
        (ok (typep (aref items 0) 'library-schemas:item))
        (let ((query (dump (bound-query *library-env*)))
              (headers (getf *library-env* :headers)))
          (ok (= 5 (gethash "limit" query)))
          (ok (equalp #("a b" "c&d") (gethash "tag" query)))
          (ok (eq nil (gethash "available" query :absent)))
          (ok (string= "t-1" (%get (bound-header *library-env*) "X-Trace")))
          (ok (string= "Bearer s3cret" (gethash "authorization" headers))))))
    (testing "unsupplied arguments are not sent"
      (list-items)
      (ok (equal "" (or (getf *library-env* :query-string) ""))))
    (testing "no content"
      (ok (equal '(nil 204) (subseq (multiple-value-list (delete-item 1)) 0 2))))
    (testing "octets in, a bare integer out"
      (ok (= 4 (put-cover 1 (coerce #(0 1 2 255) '(vector (unsigned-byte 8)))))))
    (testing "a tagged union"
      (ok (typep (echo-shape '(:kind "box" :w 2)) 'library-schemas:box))
      (ok (signals (echo-shape '(:kind "cone" :w 2)) 'schema-validation-error)))))

(deftest unknown-fields-survive
  (with-library (:items (list (%obj "id" 7 "title" "t" "x" (%obj "y" #(1 nil :null))
                                    "publisher" (%obj "author" (%obj "company" "MIT" "z" 1)))))
    (let ((item (get-item 7)))
      (ok (equalp #(1 nil :null) (%get item "x" "y")))
      (ok (string= "MIT" (%get item "publisher" "author" "company")))
      (ok (= 1 (%get item "publisher" "author" "z"))))))

(deftest errors-are-conditions
  (with-library ()
    (testing "a documented error"
      (let ((c (handler-case (get-item 99) (api-client-error (c) c))))
        (ok (typep c 'api-response-error))
        (ok (= 404 (api-response-error-status c)))
        (ok (string= "getItem" (api-response-error-operation-id c)))
        (ok (typep (api-response-error-body c) 'library-schemas:problem))
        (ok (string= "missing" (library-schemas:code (api-response-error-body c))))
        (ok (search "404" (princ-to-string c)))))
    (testing "use-value"
      (ok (eq :none (handler-bind ((api-response-error (lambda (c) (use-value :none c))))
                      (get-item 99)))))
    (testing "retry sends the request again"
      (let ((tries 0))
        (ok (string= "late"
                     (library-schemas:title
                      (handler-bind ((api-response-error
                                       (lambda (c)
                                         (incf tries)
                                         (push (%obj "id" 5 "title" "late") *library-items*)
                                         (invoke-restart (find-restart 'retry-request c)))))
                        (get-item 5)))))
        (ok (= 1 tries))))
    (testing "the server answers its own errors"
      (let ((c (handler-case (list-items :limit 1000) (api-client-error (c) c))))
        (ok (= 422 (api-response-error-status c))))
      (let ((c (handler-case (get-motd) (api-server-error (c) c))))
        (ok (= 501 (api-response-error-status c)))))
    (testing "an answer that does not fit the document"
      (push (%obj "id" 6 "title" 6) *library-items*)
      (ok (signals (get-item 6) 'api-response-mismatch))
      (ok (= 6 (gethash "title" (handler-bind ((api-response-mismatch #'continue))
                                  (get-item 6)))))
      (ok (signals (delete-item 13) 'api-response-mismatch)))
    (testing "a bad body is caught before it is sent"
      (ok (signals (add-item '(:title "")) 'schema-validation-error)))))

(deftest matrix-server-generates
  (multiple-value-bind (forms skipped) (%matrix t :kind #'generate-server :backend *server-backend*)
    (ok (= 1 (%defuns forms)))
    (ok (equal '("peekEvents" "inviteUser") (mapcar #'car skipped))
        "two operations have the method and path of another one")
    (let ((*error-output* (make-broadcast-stream)))
      (mapc #'eval forms))
    (ok (= 170 (let ((n 0))
                 (stack-http-server:map-routes (lambda (&rest args)
                                                 (declare (ignore args)) (incf n))
                                               (funcall 'make-matrix-router))
                 n)))))
