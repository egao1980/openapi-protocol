(defsystem "openapi-protocol"
  :version "0.6.0"
  :description "OpenAPI 3.x: emit, request binding, read, generate clients and servers (stack-openapi)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "schema-protocol" "0.10.3") (:version "schema-protocol-json" "0.9.2")
               (:version "json-protocol" "0.22.0") (:version "yaml-protocol" "0.14.1")
               (:version "json-patch" "0.1.0") (:version "encoding-protocol" "0.26.1")
               (:version "buffer-protocol" "0.6.0") (:version "http-server-protocol" "0.19.0")
               (:version "mime-protocol" "0.7.0") "closer-mop" "quri")
  :properties (:cl-repo (:ci (:with ("json-backend-jzon"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "names")
               (:file "api")
               (:file "parse")
               (:file "bundle")
               (:file "document")
               (:file "encode")
               (:file "binding")
               (:file "router-document")
               (:file "clack")
               (:file "call")
               (:file "generate")
               (:file "generate-server"))
  :in-order-to ((test-op (test-op "openapi-protocol/tests"))))

(defsystem "openapi-protocol/client"
  :description "Generated clients on http-protocol"
  :depends-on ("openapi-protocol" (:version "http-protocol" "0.16.0"))
  :pathname "src"
  :components ((:file "client-stack")))

(defsystem "openapi-protocol/server"
  :description "Generated servers on http-server-protocol"
  :depends-on ("openapi-protocol" (:version "http-server-protocol" "0.19.0"))
  :pathname "src"
  :components ((:file "server-stack")))

(defsystem "openapi-protocol/tests"
  :depends-on ("openapi-protocol" "openapi-protocol/client" "openapi-protocol/server"
               "json-backend-jzon" "schema-protocol" "schema-protocol-json"
               "unicode-protocol" (:version "cl-stack-unicode" "0.1.3")
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               (:version "http-backend-async" "0.10.2")
               (:version "event-backend-libuv" "0.2.17")
               (:version "http-server-backend-async" "0.7.1")
               "flexi-streams")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "document-test")
               (:file "encode-test")
               (:file "clack-test")
               (:file "binding-test")
               (:file "import-test")
               (:file "parity-test")
               (:file "generate-test")
               (:file "server-test")
               (:file "component-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
