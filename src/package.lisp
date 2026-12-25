(defpackage #:middleware-static
  (:use #:cl #:middleware-protocol #:middleware-backend-clack)
  (:nicknames #:stack-middleware-static)
  (:documentation "Static files for middleware-protocol handlers (middleware-protocol#6).")
  (:export
   ;; the mixin and its options
   #:static-files-handler
   #:static-files-handler-root
   #:static-files-handler-prefix
   #:static-files-handler-index
   #:static-files-handler-hidden
   #:static-files-handler-policy
   #:static-files-handler-cache-control
   #:static-files-handler-etag
   #:static-files-handler-chunk-size
   ;; the plain Clack app
   #:static-files-app
   ;; the protocol
   #:static-files-answer
   #:static-files-content-type
   #:static-files-policy
   ;; decisions and explanations
   #:static-files-decision
   #:explain-static-files
   #:static-decision
   #:static-decision-name
   #:static-decision-allowed-p
   #:static-decision-refusal
   #:static-decision-policy-decision
   ;; conditions
   #:static-option-error
   #:static-option-error-option
   #:static-request-refused
   #:static-request-refused-request
   #:static-request-refused-path
   #:static-request-refused-reason
   #:static-request-refused-decision))
