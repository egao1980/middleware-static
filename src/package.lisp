(defpackage #:middleware-static
  (:use #:cl #:middleware-protocol #:middleware-backend-clack)
  (:nicknames #:stack-middleware-static)
  (:documentation "Static files for middleware-protocol handlers (middleware-protocol#6)."))
