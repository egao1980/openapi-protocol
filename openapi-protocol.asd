(defsystem "openapi-protocol"
  :version "0.4.1"
  :description "OpenAPI 3.x emit + request binding from schema-protocol on http-server-protocol routes (stack-openapi)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "schema-protocol" "0.2.4") (:version "schema-protocol-json" "0.4.0") "json-protocol"
               "yaml-protocol" "encoding-protocol" (:version "buffer-protocol" "0.6.0") (:version "http-server-protocol" "0.11.0")
               "closer-mop" "quri")
  :properties (:cl-repo (:ci (:with ("json-backend-jzon"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "document")
               (:file "encode")
               (:file "binding")
               (:file "router-document")
               (:file "clack"))
  :in-order-to ((test-op (test-op "openapi-protocol/tests"))))

(defsystem "openapi-protocol/tests"
  :depends-on ("openapi-protocol" "json-backend-jzon" "schema-protocol" (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               "flexi-streams")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "document-test")
               (:file "encode-test")
               (:file "clack-test")
               (:file "binding-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
