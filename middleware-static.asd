(defsystem "middleware-static"
  :version "0.0.0"
  :description "middleware-protocol mixin STATIC-FILES-HANDLER: a URL prefix served from a cl-stack-pathlib directory"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "middleware-protocol" "0.4.0")
               (:version "middleware-backend-clack" "0.2.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")))
