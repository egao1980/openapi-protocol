(defpackage #:openapi-protocol
  (:use #:cl)
  (:nicknames #:stack-openapi)
  (:export #:openapi-error
           #:openapi-error-message
           #:unknown-schema
           #:unknown-schema-name
           #:unknown-format
           #:unknown-format-format

           #:make-document
           #:component-key
           #:component-schema
           #:component-schemas
           #:schema-ref
           #:path-item
           #:operation
           #:request-body
           #:response
           #:responses

           #:encode
           #:decode

           #:document-app
           #:wrap-app

           ;; request binding (#2)
           #:request-error
           #:request-error-status
           #:request-error-title
           #:request-validation-error
           #:request-validation-error-issues
           #:request-body-malformed
           #:unsupported-media-type
           #:unsupported-media-type-content-type
           #:request-body-too-large
           #:request-body-too-large-limit
           #:*max-body-length*
           #:operation-spec
           #:make-operation-spec
           #:operation-path-schema
           #:operation-query-schema
           #:operation-body-schema
           #:operation-body-required
           #:operation-coerce-body
           #:operation-id
           #:operation-summary
           #:operation-description
           #:operation-tags
           #:operation-responses
           #:route-operation
           #:bound-path
           #:bound-query
           #:bound-body
           #:bind-request
           #:binding-app
           #:add-operation
           #:validation-problem
           #:validation-issue
           #:problem-type
           #:problem-title
           #:problem-status
           #:problem-detail
           #:problem-errors
           #:problem-response
           #:problem-detail-text
           #:openapi-template
           #:router-paths))

(in-package #:openapi-protocol)
