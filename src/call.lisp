(in-package #:openapi-protocol)

;;;; What a generated client does at run time, up to the HTTP call itself (#15):
;;;; arguments → a request, a response → a value or a condition. No HTTP library
;;;; here; the backend's GENERATE-CALL form sends the request.

(defclass api-client ()
  ((base-url :initarg :base-url :initform "" :accessor api-client-base-url)
   (credentials :initarg :credentials :initform '() :accessor api-client-credentials
                :documentation "Alist security scheme name → token, key or \"user:password\".")
   (headers :initarg :headers :initform '() :accessor api-client-headers
            :documentation "Alist sent with every request.")
   (transport :initarg :transport :initform nil :accessor api-client-transport
              :documentation "The HTTP client object of the backend, or NIL for its default."))
  (:documentation "Where an API is and how to sign in to it."))

(defun make-api-client (&rest initargs &key base-url credentials headers transport)
  (declare (ignore base-url credentials headers transport))
  (apply #'make-instance 'api-client initargs))

(defmethod print-object ((client api-client) stream)
  (print-unreadable-object (client stream :type t)
    (write-string (api-client-base-url client) stream)))

(defclass api-request ()
  ((operation :initarg :operation :reader api-request-operation
              :documentation "The operation's description, a plist.")
   (method :initarg :method :reader api-request-method)
   (url :initarg :url :reader api-request-url)
   (headers :initarg :headers :reader api-request-headers
            :documentation "Alist, names in lower case.")
   (body :initarg :body :initform nil :reader api-request-body
         :documentation "Octets, a binary stream or NIL.")
   (client :initarg :client :reader api-request-client))
  (:documentation "What a backend has to send."))

(defmethod print-object ((request api-request) stream)
  (print-unreadable-object (request stream :type t)
    ;; the query may hold a key
    (let ((url (api-request-url request)))
      (format stream "~A ~A" (api-request-method request)
              (subseq url 0 (position #\? url))))))

;;; Parameters

(defun %scalar-text (value)
  (cond ((stringp value) value)
        ((eq value t) "true")
        ((null value) "false")
        ((eq value :null) "null")
        ((integerp value) (format nil "~D" value))
        ((symbolp value) (string-downcase value))
        ((realp value) (json-protocol:encode value))
        (t (princ-to-string value))))

(defun %argument-kind (value)
  (cond ((or (hash-table-p value) (typep value 'stack-schema:schema-object)) :object)
        ((or (consp value) (and (vectorp value) (not (stringp value)))) :array)
        (t :scalar)))

(defun %argument-members (value)
  (loop for (k . v) in (%members (if (hash-table-p value) value (stack-schema:dump value)))
        collect (cons k (%scalar-text v))))

(defun %encode (text) (stack-encoding:percent-encode text))

(defun %query-pairs-of (parameter value)
  "Encoded query pairs, \"name=value\", of VALUE."
  (destructuring-bind (&key name style explode content-type &allow-other-keys) parameter
    (flet ((pair (name text) (format nil "~A=~A" (%encode name) text))
           (joined (texts)
             (format nil (ecase style
                           ((:form :deep-object) "~{~A~^,~}")
                           (:space-delimited "~{~A~^%20~}")
                           (:pipe-delimited "~{~A~^%7C~}"))
                     (mapcar #'%encode texts))))
      (if content-type
          (list (pair name (%encode (json-protocol:encode (%json-tree value)))))
          (ecase (%argument-kind value)
            (:scalar (list (pair name (%encode (%scalar-text value)))))
            (:array
             (let ((texts (map 'list #'%scalar-text value)))
               (cond ((null texts) '())
                     (explode (mapcar (lambda (text) (pair name (%encode text))) texts))
                     (t (list (pair name (joined texts)))))))
            (:object
             (let ((members (%argument-members value)))
               (cond ((eq style :deep-object)
                      (loop for (k . v) in members
                            collect (pair (format nil "~A[~A]" name k) (%encode v))))
                     (explode (loop for (k . v) in members collect (pair k (%encode v))))
                     (t (list (pair name (joined (loop for (k . v) in members
                                                       collect k collect v)))))))))))))

(defun %simple-text (parameter value encode &optional (separator ","))
  "VALUE in the simple style of path and header parameters. SEPARATOR stands
between the members of an exploded array or object."
  (destructuring-bind (&key explode content-type &allow-other-keys) parameter
    (flet ((joined (texts)
             (with-output-to-string (out)
               (loop for (text . more) on texts
                     do (write-string text out)
                        (when more (write-string (if explode separator ",") out))))))
      (if content-type
          (funcall encode (json-protocol:encode (%json-tree value)))
          (ecase (%argument-kind value)
            (:scalar (funcall encode (%scalar-text value)))
            (:array (joined (map 'list (lambda (v) (funcall encode (%scalar-text v))) value)))
            (:object (joined (loop for (k . v) in (%argument-members value)
                                   for name = (funcall encode k) for text = (funcall encode v)
                                   if explode collect (format nil "~A=~A" name text)
                                     else collect name and collect text))))))))

(defun %path-text (parameter value)
  "VALUE as RFC 6570 expands it in a path; \"\" for an array or object without members."
  (destructuring-bind (&key name style explode content-type &allow-other-keys) parameter
    (let ((kind (if content-type :scalar (%argument-kind value))) (name (%encode name)))
      (flet ((expanded (prefix separator)
               (let ((text (%simple-text parameter value #'%encode separator)))
                 (if (and (string= text "") (not (eq kind :scalar)))
                     ""
                     (concatenate 'string prefix text)))))
        (ecase style
          (:simple (expanded "" ","))
          (:label (expanded "." "."))
          (:matrix (cond ((and explode (eq kind :object)) (expanded ";" ";"))
                         ((equal value "") (format nil ";~A" name))
                         (t (let ((prefix (format nil ";~A=" name)))
                              (expanded prefix prefix))))))))))

(defun %replace-hole (template name text)
  (let* ((hole (format nil "{~A}" name))
         (at (search hole template)))
    (if at
        (concatenate 'string (subseq template 0 at) text (subseq template (+ at (length hole))))
        template)))

;;; Security

(defun %credential-parts (scheme credential)
  "→ headers, query pairs, cookies for SCHEME, (name kind [in parameter])."
  (destructuring-bind (name kind &optional in parameter) scheme
    (declare (ignore name))
    (ecase kind
      (:bearer (values (list (cons "authorization" (format nil "Bearer ~A" credential)))))
      (:basic (values (list (cons "authorization"
                                  (format nil "Basic ~A"
                                          (stack-encoding:encode
                                           (stack-encoding:encode-utf-8 credential)
                                           :encoding :base64))))))
      (:api-key
       (ecase in
         (:header (values (list (cons (string-downcase parameter) credential))))
         (:query (values nil (list (format nil "~A=~A" (%encode parameter)
                                           (%encode credential)))))
         (:cookie (values nil nil (list (format nil "~A=~A" parameter credential)))))))))

(defun %security-parts (client alternatives)
  "The parts for the first of ALTERNATIVES CLIENT has every credential for."
  (flet ((credential (scheme)
           (cdr (assoc (first scheme) (api-client-credentials client) :test #'string=))))
    (let ((usable (find-if (lambda (schemes) (and schemes (every #'credential schemes)))
                           alternatives))
          headers query cookies)
      (dolist (scheme usable (values headers query cookies))
        (multiple-value-bind (h q c) (%credential-parts scheme (credential scheme))
          (setf headers (append headers h) query (append query q)
                cookies (append cookies c)))))))

;;; Request

(defun %encode-body (operation body)
  (destructuring-bind (&key content-type schema &allow-other-keys) (getf operation :body)
    (flet ((json () (dump-content (api-schema (getf operation :schemas) schema) body)))
      (cond
        ((%json-media-type-p content-type) (json-protocol:encode-to-octets (json)))
        ((string-equal content-type "application/x-www-form-urlencoded")
         (stack-encoding:encode-utf-8
          (format nil "~{~A~^&~}"
                  (loop for (k . v) in (%members (json))
                        append (%query-pairs-of (list :name k :style :form :explode t) v)))))
        ((stringp body) (stack-encoding:encode-utf-8 body))
        (t body)))))

(defun %accept (operation)
  (let ((types (remove-duplicates
                (loop for (nil . content) in (getf operation :responses)
                      append (mapcar #'car content))
                :test #'string-equal :from-end t)))
    (format nil "~:[*/*~;~:*~{~A~^, ~}~]" types)))

(defun %override-headers (headers)
  "HEADERS with names in lower case; the first of a name wins. One that would
end its line signals."
  (flet ((check (name text)
           (when (and (stringp text)
                      (find-if (lambda (c) (member (char-code c) '(13 10 0))) text))
             ;; without the value: it may be a credential
             (error 'openapi-error
                    :message (format nil "line break or NUL in the header ~S" name)))))
    (remove-duplicates (loop for (name . value) in headers
                             do (check name name)
                                (check name value)
                             collect (cons (string-downcase name) value))
                       :key #'car :test #'string= :from-end t)))

(defun make-api-request (client operation arguments &key (body 'unsupplied) headers)
  "The API-REQUEST for OPERATION, a description GENERATE-CLIENT writes.
ARGUMENTS go with its :parameters, the symbol UNSUPPLIED for one left out.
HEADERS win over the parameters', those over the client's."
  (let ((path (getf operation :path)) (query '()) (given '()) (cookies '())
        (spec (getf operation :body)))
    (flet ((missing (name)
             (error 'missing-argument :operation-id (getf operation :operation-id) :name name)))
      (loop
              for parameter in (getf operation :parameters)
              for value in arguments
              for name = (getf parameter :name)
              for path-p = (eq :path (getf parameter :in))
              ;; NIL is false for a boolean, no elements for an array, else no value
              for no-elements = (and (null value) (getf parameter :array) (not path-p))
              do (cond
                   (no-elements)
                   ((or (eq value 'unsupplied)
                        (and (null value) (or (getf parameter :array) (not (getf parameter :boolean)))))
                    (when (or (getf parameter :required) path-p)
                      (missing name)))
                   (t (ecase (getf parameter :in)
                        (:path (let ((text (%path-text parameter value)))
                                 (cond ((string= text "") (missing name))
                                       ;; an HTTP library may take these for steps in the path
                                       ((member text '("." "..") :test #'string=)
                                        (error 'openapi-error
                                               :message (format nil "~S as the path parameter ~A" text name))))
                                 (setf path (%replace-hole path name text))))
                        (:query (setf query (append query (%query-pairs-of parameter value))))
                        (:header (push (cons name (%simple-text parameter value #'identity)) given))
                        (:cookie (push (format nil "~A=~A" name
                                               (%simple-text parameter value #'%encode))
                                       cookies))))))
      (when (and (eq body 'unsupplied) (getf spec :required)) (missing "body"))
      (let ((octets (if (or (null spec) (eq body 'unsupplied)) nil (%encode-body operation body))))
        (multiple-value-bind (auth-headers auth-query auth-cookies)
            (%security-parts client (getf operation :security))
          (let ((cookies (append (nreverse cookies) auth-cookies)))
            (make-instance
             'api-request
             :client client :operation operation :method (getf operation :method)
             :url (format nil "~A~A~@[?~{~A~^&~}~]"
                          (string-right-trim "/" (api-client-base-url client))
                          path (append query auth-query))
             :headers (%override-headers
                       (append headers given auth-headers
                               (and cookies (list (cons "cookie" (format nil "~{~A~^; ~}" cookies))))
                               (and octets (list (cons "content-type" (getf spec :content-type))))
                               (api-client-headers client)
                               (list (cons "accept" (%accept operation)))))
             :body octets)))))))

;;; Response

(defun %response-content (operation status)
  "The documented content of STATUS, an alist, and whether STATUS is documented."
  (let* ((responses (getf operation :responses))
         (entry (or (assoc status responses)
                    (assoc (nth (1- (floor status 100)) '(:1xx :2xx :3xx :4xx :5xx)) responses)
                    (assoc :default responses))))
    (values (cdr entry) (and entry t))))

(defun %media-schema (content media-type)
  "The schema for MEDIA-TYPE in CONTENT; any JSON type stands for another one."
  (cdr (or (assoc media-type content :test #'string-equal)
           (and (%json-media-type-p media-type)
                (find-if #'%json-media-type-p content :key #'car)))))

(defun %header (name headers)
  (cdr (assoc name headers :test #'string-equal)))

(defun %decode-response (operation status headers body)
  "The value of BODY (octets, text or NIL): checked JSON, a string for text, else
the octets."
  (let* ((content (%response-content operation status))
         (type (or (%header "content-type" headers) (car (first content)))))
    (flet ((off-document (raw cause)
             (restart-case
                 (error 'api-response-mismatch
                        :operation-id (getf operation :operation-id) :status status
                        :headers headers :body raw :cause cause)
               (continue ()
                 :report "Use the body unchecked."
                 raw))))
      (multiple-value-bind (media-type malformed) (and type (%media-type type))
        (cond
          ((or (null body) (zerop (length body))) nil)
          (malformed (off-document body malformed))
          ((null media-type) body)
          ((%json-media-type-p media-type)
           (multiple-value-bind (json failure)
               (handler-case (if (stringp body)
                                 (json-protocol:decode body)
                                 (json-protocol:decode-octets body))
                 ((or json-protocol:json-error stack-encoding:encoding-error) (e)
                   (values nil e)))
             (if failure
                 (off-document body failure)
                 (handler-case (parse-content
                                (api-schema (getf operation :schemas)
                                            (%media-schema content media-type))
                                json)
                   (stack-schema:schema-validation-error (e) (off-document json e))))))
          ((and (uiop:string-prefix-p "text/" media-type) (not (stringp body)))
           (stack-encoding:decode-utf-8-lenient body))
          (t body))))))

(defun %response-value (operation status headers body)
  (if (< status 400)
      (values (%decode-response operation status headers body) status headers)
      (error (if (< status 500) 'api-client-error 'api-server-error)
             :operation-id (getf operation :operation-id)
             :status status :headers headers
             ;; an error body off the document is still the error's body
             :body (handler-bind ((api-response-mismatch #'continue))
                     (%decode-response operation status headers body)))))

(defun call-api (request send)
  "Call SEND, a function of no arguments that sends REQUEST and returns status,
headers (an alist) and body (octets, text or NIL). → the decoded body, the
status and the headers.

A status of 400 or more signals API-RESPONSE-ERROR. RETRY-REQUEST (send again)
and USE-VALUE are there for that and for any error of the HTTP library."
  (loop
    (restart-case
        (return
          (multiple-value-bind (status headers body) (funcall send)
            (%response-value (api-request-operation request) status headers body)))
      (retry-request ()
        :report (lambda (stream) (format stream "Send ~A again." request)))
      (use-value (value)
        :report "Return a value in place of the response."
        (return value)))))
