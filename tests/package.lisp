(defpackage #:middleware-static/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:static #:middleware-static)
                    (#:mw #:middleware-protocol)
                    (#:clack #:middleware-backend-clack)
                    (#:headers #:middleware-headers)
                    (#:pl #:cl-stack-pathlib)
                    (#:policy #:policy-protocol)
                    (#:server #:http-server-protocol)))
