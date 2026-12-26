(defsystem "middleware-static"
  :version "0.2.1"
  :description "middleware-protocol mixin STATIC-FILES-HANDLER and Clack app STATIC-FILES-APP: a URL prefix served from a cl-stack-pathlib directory (ETag, Range, media types, policy-protocol)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "middleware-protocol" "0.4.0")
               (:version "middleware-backend-clack" "0.2.0")
               (:version "cl-stack-pathlib" "0.27.0")
               (:version "mime-protocol" "0.6.1")
               (:version "policy-protocol" "0.6.1")
               (:version "logic-protocol" "0.9.0")
               (:version "logic-backend-datalog" "0.8.1")
               (:version "datetime-protocol" "0.9.0")
               (:version "encoding-protocol" "0.21.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "syntax")
               (:file "options")
               (:file "resolve")
               (:file "response")
               (:file "static"))
  :in-order-to ((test-op (test-op "middleware-static/tests"))))

(defsystem "middleware-static/tests"
  :depends-on ("middleware-static"
               (:version "middleware-headers" "0.2.0")
               (:version "http-server-protocol" "0.10.0")
               (:version "http-server-backend-hunchentoot" "0.6.5")
               (:version "io-socket" "0.13.0")
               (:version "http-protocol" "0.13.0")
               (:version "http-backend-async" "0.8.1")
               (:version "event-backend-libuv" "0.2.14")
               "bordeaux-threads"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "path-test")
               (:file "serve-test")
               (:file "conditional-test")
               (:file "handler-test")
               (:file "socket-test")
               (:file "review-test")
               (:file "names-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
