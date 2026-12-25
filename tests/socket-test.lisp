;;;; Real sockets: the static app behind HTTP-SERVER-PROTOCOL:SERVE on the
;;;; default (Hunchentoot) backend, the one ui-wire's listener serves through.
;;;; Requests go out as raw request lines over an io-socket connection, so no
;;;; client normalises a path on the way, and through the stack's HTTP client
;;;; (http-backend-async on libuv) for the ordinary cases.
;;;;
;;;; The site is mounted the way MAKE-WIRE-LISTENER ... :APP calls an app: one
;;;; path is the listener's own, every other request goes to the app given.
;;;; Not run here: http-server-backend-async, Woo (Unix), HTTP/2 (TLS).

(in-package #:middleware-static/tests)

(defparameter +big-size+ (+ (* 3 1024 1024) 17))

(defvar *site* nil "plist :server :port :token :root :base of the running site.")

(defun fresh-token ()
  (format nil "wire-~36R" (random (expt 36 16) (make-random-state t))))

(defun site-cache-control (name)
  (if (member name '("index.html" "flutter_service_worker.js" "flutter_bootstrap.js")
              :test #'string=)
      "no-cache"
      "public, max-age=3600"))

(defun site-app (root token)
  (let ((static (static:static-files-app root :cache-control #'site-cache-control)))
    (lambda (env)
      (if (equal (getf env :path-info) "/ws")
          (list 200 '(:content-type "text/plain") (list token))
          (funcall static env)))))

(defun site ()
  "The running site, started on first use on a port the system chose."
  (or *site*
      (multiple-value-bind (root base) (make-local-tree)
        (let ((started nil))
          (unwind-protect
               (let* ((token (fresh-token))
                      (app (site-app root token))
                      (server (progn (write-file root "big.bin" (pattern-octets +big-size+))
                                (server:serve app :host "127.0.0.1" :port 0))))
                 (push (lambda ()
                         (ignore-errors (server:stop server))
                         (ignore-errors (pl:rmtree base))
                         (setf *site* nil))
                       *cleanups*)
                 (setf started t
                       *site* (list :server server :port (server:server-port server)
                                    :token token :root root :base base)))
            (unless started (ignore-errors (pl:rmtree base))))))))

(defun site-port () (getf (site) :port))

;;; A raw HTTP/1.1 exchange

(defstruct wire status headers body raw)

(defmethod print-object ((wire wire) stream)
  ;; a failed assertion prints its values: never megabytes of body
  (print-unreadable-object (wire stream :type t)
    (format stream "~S ~S body: ~D octets"
            (wire-status wire) (wire-headers wire) (length (wire-body wire)))))

(defun ascii (string)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code string))

(defun latin1 (octets &key (start 0) end)
  (map 'string #'code-char (subseq octets start end)))

(defun crlf-lines (&rest lines)
  (format nil "~{~A~C~C~}~C~C"
          (loop for line in lines append (list line #\Return #\Newline))
          #\Return #\Newline))

(defun read-to-end (stream)
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (parts '()))
    (loop for n = (read-sequence buffer stream)
          do (push (subseq buffer 0 n) parts)
          while (= n (length buffer)))
    (join-octets (nreverse parts))))

(defun exchange (port text &key (timeout 30))
  "Send TEXT to 127.0.0.1:PORT and return every octet the server answers until
it closes the connection."
  (let ((stream (io-socket:socket-connect "127.0.0.1" port :connect-timeout timeout
                                                         :read-timeout timeout
                                                         :write-timeout timeout)))
    (unwind-protect
         (progn (write-sequence (ascii text) stream)
                (finish-output stream)
                (read-to-end stream))
      (close stream))))

(defun dechunk (octets)
  (let ((parts '()) (at 0))
    (loop
      (let* ((eol (search #(13 10) octets :start2 at))
             (size (and eol (parse-integer (latin1 octets :start at :end eol)
                                           :radix 16 :junk-allowed t))))
        (when (or (null size) (zerop size)) (return))
        (push (subseq octets (+ eol 2) (+ eol 2 size)) parts)
        (setf at (+ eol 2 size 2))))
    (join-octets (nreverse parts))))

(defun parse-wire (octets)
  (let* ((end (search #(13 10 13 10) octets))
         (head (uiop:split-string (remove #\Return (latin1 octets :end end))
                                  :separator '(#\Newline)))
         (headers (loop for line in (rest head)
                        for colon = (position #\: line)
                        when colon
                          collect (cons (string-downcase (subseq line 0 colon))
                                        (string-trim " " (subseq line (1+ colon))))))
         (body (subseq octets (+ end 4))))
    (make-wire :status (parse-integer (first head) :start 9 :end 12)
               :headers headers
               :body (if (search "chunked" (or (cdr (assoc "transfer-encoding" headers
                                                           :test #'string=))
                                               ""))
                         (dechunk body)
                         body)
               :raw octets)))

(defun wire-header (wire name)
  (cdr (assoc name (wire-headers wire) :test #'string=)))

(defun http (target &key (method "GET") headers)
  "One request for TARGET, sent as written, on a connection of its own."
  (parse-wire
   (exchange (site-port)
             (apply #'crlf-lines
                    (format nil "~A ~A HTTP/1.1" method target)
                    (format nil "Host: 127.0.0.1:~D" (site-port))
                    "Connection: close"
                    headers))))

(defun wire-leak-p (wire)
  (some (lambda (marker) (search (ascii marker) (wire-raw wire))) (markers)))

;;; The server is ours (http-server-protocol#105: on Windows a second server can
;;; bind a port in use), and the app sits beside another handler

(deftest the-site-answers-beside-the-wire
  (let ((token (getf (site) :token)))
    (testing "the listener's own path"
      (let ((wire (http "/ws")))
        (ok (eql 200 (wire-status wire)))
        (ok (equal token (latin1 (wire-body wire))))))
    (testing "every other path is the static app's"
      (let ((wire (http "/")))
        (ok (eql 200 (wire-status wire)))
        (ok (equalp (file-content "index.html") (wire-body wire)))
        (ok (equal "text/html; charset=utf-8" (wire-header wire "content-type"))))
      (ok (eql 404 (wire-status (http "/ws/"))))
      (ok (eql 404 (wire-status (http "/wsx"))))
      (ok (eql 404 (wire-status (http "/nope")))))))

;;; What goes over the wire for a file

(deftest a-file-over-the-wire
  (let* ((content (file-content "hello.txt"))
         (wire (http "/hello.txt")))
    (ok (eql 200 (wire-status wire)))
    (ok (equalp content (wire-body wire)))
    (ok (equal "text/plain; charset=utf-8" (wire-header wire "content-type")))
    (ok (equal (princ-to-string (length content)) (wire-header wire "content-length")))
    (ok (equal (strong-etag content) (wire-header wire "etag")))
    (ok (stringp (wire-header wire "last-modified")))
    (ok (equal "bytes" (wire-header wire "accept-ranges")))
    (ok (equal "public, max-age=3600" (wire-header wire "cache-control")))
    (ok (equal "nosniff" (wire-header wire "x-content-type-options")))
    (ok (null (wire-header wire "transfer-encoding")))
    (ok (null (wire-header wire "content-encoding")))))

(deftest-parametrize a-flutter-web-build-over-the-wire
    ((target name type cache-control)
     ("/" "index.html" "text/html; charset=utf-8" "no-cache")
     ("/index.html" "index.html" "text/html; charset=utf-8" "no-cache")
     ("/flutter_service_worker.js" "flutter_service_worker.js"
      "text/javascript; charset=utf-8" "no-cache")
     ("/flutter_bootstrap.js" "flutter_bootstrap.js" "text/javascript; charset=utf-8" "no-cache")
     ("/main.dart.js" "main.dart.js" "text/javascript; charset=utf-8" "public, max-age=3600")
     ("/main.dart.mjs" "main.dart.mjs" "text/javascript; charset=utf-8" "public, max-age=3600")
     ("/main.dart.wasm" "main.dart.wasm" "application/wasm" "public, max-age=3600")
     ("/manifest.json" "manifest.json" "application/json; charset=utf-8" "public, max-age=3600")
     ("/favicon.ico" "favicon.ico" "image/x-icon" "public, max-age=3600")
     ("/assets/pic.png" "assets/pic.png" "image/png" "public, max-age=3600")
     ("/assets/logo.svg" "assets/logo.svg" "image/svg+xml; charset=utf-8" "public, max-age=3600")
     ("/assets/fonts/Roboto.ttf" "assets/fonts/Roboto.ttf" "font/ttf" "public, max-age=3600")
     ("/assets/fonts/Inter.woff2" "assets/fonts/Inter.woff2" "font/woff2"
      "public, max-age=3600"))
  (let ((wire (http target))
        (content (file-content name)))
    (ok (eql 200 (wire-status wire)))
    (ok (equal type (wire-header wire "content-type")))
    (ok (equal cache-control (wire-header wire "cache-control")))
    (ok (equal (strong-etag content) (wire-header wire "etag")))
    (ok (equalp content (wire-body wire)))))

(deftest head-over-the-wire
  (dolist (name '("hello.txt" "main.dart.wasm" "big.bin"))
    (let* ((size (if (string= name "big.bin") +big-size+ (length (file-content name))))
           (wire (http (concatenate 'string "/" name) :method "HEAD")))
      (testing name
        (ok (eql 200 (wire-status wire)))
        ;; the length of the file, not of the empty body
        (ok (equal (princ-to-string size) (wire-header wire "content-length")))
        (ok (stringp (wire-header wire "etag")))
        (ok (eql 0 (length (wire-body wire))))))))

(deftest conditional-requests-over-the-wire
  (let* ((first (http "/hello.txt"))
         (etag (wire-header first "etag"))
         (date (wire-header first "last-modified")))
    (let ((wire (http "/hello.txt" :headers (list (format nil "If-None-Match: ~A" etag)))))
      (ok (eql 304 (wire-status wire)))
      (ok (eql 0 (length (wire-body wire))))
      (ok (equal etag (wire-header wire "etag")))
      (ok (equal "public, max-age=3600" (wire-header wire "cache-control"))))
    (ok (eql 304 (wire-status (http "/hello.txt" :headers '("If-None-Match: *")))))
    (ok (eql 304 (wire-status
                  (http "/hello.txt" :headers (list (format nil "If-Modified-Since: ~A" date))))))
    (ok (eql 200 (wire-status (http "/hello.txt" :headers '("If-None-Match: \"other\"")))))
    (ok (eql 200 (wire-status
                  (http "/hello.txt"
                        :headers '("If-Modified-Since: Thu, 01 Jan 1970 00:00:00 GMT")))))))

(deftest ranges-over-the-wire
  (let ((wire (http "/alpha.txt" :headers '("Range: bytes=2-5"))))
    (ok (eql 206 (wire-status wire)))
    (ok (equal "bytes 2-5/26" (wire-header wire "content-range")))
    (ok (equal "4" (wire-header wire "content-length")))
    (ok (equalp (utf8 "cdef") (wire-body wire))))
  (let ((wire (http "/alpha.txt" :headers '("Range: bytes=-3"))))
    (ok (eql 206 (wire-status wire)))
    (ok (equalp (utf8 "xyz") (wire-body wire))))
  (let ((wire (http "/alpha.txt" :headers '("Range: bytes=26-"))))
    (ok (eql 416 (wire-status wire)))
    (ok (equal "bytes */26" (wire-header wire "content-range")))
    (ok (not (search "abc" (latin1 (wire-body wire))))))
  (let ((wire (http "/alpha.txt" :headers '("Range: bytes=0-1,3-4"))))
    (ok (eql 200 (wire-status wire)))
    (ok (equalp (utf8 +alphabet+) (wire-body wire)))))

(deftest a-large-file-over-the-wire
  ;; octets are compared by hash, outside the assertion: a failed assertion
  ;; prints the values it names
  (let* ((content (pattern-octets +big-size+))
         (content-hash (sha256-hex content))
         (content-etag (strong-etag content))
         (middle-hash (sha256-hex (subseq content 1048570 2097161)))
         (tail-hash (sha256-hex (subseq content (- +big-size+ 5)))))
    (let* ((wire (http "/big.bin"))
           (body-length (length (wire-body wire)))
           (body-hash (sha256-hex (wire-body wire))))
      (ok (eql 200 (wire-status wire)))
      (ok (equal (princ-to-string +big-size+) (wire-header wire "content-length")))
      (ok (null (wire-header wire "transfer-encoding")))
      (ok (eql +big-size+ body-length))
      (ok (equal content-hash body-hash))
      (ok (equal content-etag (wire-header wire "etag"))))
    (let* ((wire (http "/big.bin" :headers '("Range: bytes=1048570-2097160")))
           (body-hash (sha256-hex (wire-body wire))))
      (ok (eql 206 (wire-status wire)))
      (ok (equal (format nil "bytes 1048570-2097160/~D" +big-size+)
                 (wire-header wire "content-range")))
      (ok (equal middle-hash body-hash)))
    (let* ((wire (http "/big.bin" :headers (list (format nil "Range: bytes=~D-" (- +big-size+ 5)))))
           (body-hash (sha256-hex (wire-body wire))))
      (ok (eql 206 (wire-status wire)))
      (ok (equal tail-hash body-hash)))))

(deftest directories-and-methods-over-the-wire
  (let ((wire (http "/assets")))
    (ok (eql 308 (wire-status wire)))
    (ok (equal "/assets/" (wire-header wire "location"))))
  (let ((wire (http "/assets/")))
    (ok (eql 200 (wire-status wire)))
    (ok (equalp (file-content "assets/index.html") (wire-body wire))))
  (let ((wire (http "/docs/")))
    (ok (eql 404 (wire-status wire)))
    (ok (not (search "readme" (latin1 (wire-body wire))))))
  (dolist (method '("POST" "PUT" "DELETE"))
    (let ((wire (http "/hello.txt" :method method :headers '("Content-Length: 0"))))
      (ok (eql 405 (wire-status wire)))
      (ok (equal "GET, HEAD" (wire-header wire "allow")))
      (ok (not (search "hello, static world" (latin1 (wire-body wire))))))))

;;; The path forms a client would rewrite, as raw request lines

(deftest-parametrize hostile-request-lines
    ((target)
     ("/../secret.txt")
     ("/../../secret.txt")
     ("/assets/../../secret.txt")
     ("/assets/../hello.txt")
     ("/./hello.txt")
     ("/%2e%2e/secret.txt")
     ("/%2E%2E/secret.txt")
     ("/.%2e/secret.txt")
     ("/%252e%252e/secret.txt")
     ("/..%2fsecret.txt")
     ("/..%2Fsecret.txt")
     ("/%2e%2e%2fsecret.txt")
     ("/..%252fsecret.txt")
     ("/assets%2fapp.js")
     ("/..\\secret.txt")
     ("/..%5csecret.txt")
     ("/assets\\app.js")
     ("/assets%5capp.js")
     ("//secret.txt")
     ("//hello.txt")
     ("/assets//app.js")
     ("//evil.example/")
     ("/\\evil.example/")
     ("/%00")
     ("/hello.txt%00")
     ("/hello.txt%00.html")
     ("/hello%0a.txt")
     ("/%zz")
     ("/%")
     ("/%ff")
     ("/%c0%ae%c0%ae/secret.txt")
     ("/C:/Windows/win.ini")
     ("/c:secret.txt")
     ("/hello.txt::$DATA")
     ("/hello.txt:stream")
     ("/hello.txt.")
     ("/hello.txt%20")
     ("/assets./app.js")
     ("/CON")
     ("/NUL")
     ("/nul.txt")
     ("/COM1")
     ("/CON:")
     ("/.env")
     ("/%2eenv")
     ("/.git/config")
     ("/assets/.hidden.js")
     ("/.ENV")
     ("/SECRET~1")
     ("/GIT~1/config")
     ("/HELLO.TXT")
     ("/assets/APP.JS")
     ("/LONGFI~1.HTM")
     ("/leak.txt")
     ("/-secret/leak.txt")
     ("/hello.txt/")
     ("http://127.0.0.1/hello.txt")
     ("http://evil.example/../secret.txt"))
  (let ((wire (http target)))
    (ok (eql 404 (wire-status wire)))
    (ok (not (wire-leak-p wire)))
    (ok (null (wire-header wire "location")))
    (ok (null (wire-header wire "etag")))
    (ok (not (search (ascii "hello, static world") (wire-raw wire))))))

(deftest the-site-still-serves-after-hostile-requests
  (dolist (target '("/../secret.txt" "/%00" "/NUL" "/hello.txt::$DATA" "/%zz"))
    (http target))
  (let ((wire (http "/hello.txt")))
    (ok (eql 200 (wire-status wire)))
    (ok (equalp (file-content "hello.txt") (wire-body wire)))))

(deftest names-that-need-escaping-over-the-wire
  (dolist (row '(("/sp%20ace.txt" "sp ace.txt")
                 ("/caf%C3%A9.txt" "café.txt")
                 ("/a+b.txt" "a+b.txt")
                 ("/100%25.txt" "100%.txt")
                 ("/%68ello.txt" "hello.txt")
                 ("/hello.txt?x=../../secret.txt" "hello.txt")))
    (destructuring-bind (target name) row
      (let ((wire (http target)))
        (testing target
          (ok (eql 200 (wire-status wire)))
          (ok (equalp (file-content name) (wire-body wire))))))))

;;; Two requests on one connection

(deftest keep-alive
  (let* ((port (site-port))
         (one (file-content "hello.txt"))
         (raw (exchange port
                        (concatenate
                         'string
                         (crlf-lines "GET /hello.txt HTTP/1.1"
                                     (format nil "Host: 127.0.0.1:~D" port))
                         (crlf-lines "GET /alpha.txt HTTP/1.1"
                                     (format nil "Host: 127.0.0.1:~D" port)
                                     "Connection: close"))))
         (text (latin1 raw)))
    ;; both answers arrive, each with its own body, in order
    (ok (eql 2 (loop with at = 0
                     for found = (search "HTTP/1.1 200" text :start2 at)
                     while found count t do (setf at (1+ found)))))
    (let ((first-body (search (latin1 one) text))
          (second-body (search +alphabet+ text)))
      (ok (and first-body second-body (< first-body second-body))))))

;;; The stack's HTTP client

(defun call-with-client (function)
  "Call FUNCTION with a function (path &key method headers) that sends one
request through the stack's HTTP client, each on a connection of its own."
  (let* ((http-backend-async:*event-backend-maker* #'event-backend-libuv:make-libuv-backend)
         (backend (http-backend-async:make-async-backend))
         (client (http-protocol:make-http-client backend :timeout 30)))
    (unwind-protect
         (funcall function
                  (lambda (path &key (method :get) headers)
                    (http-protocol:send
                     backend client
                     (http-protocol:make-http-request
                      :method method
                      :url (format nil "http://127.0.0.1:~D~A" (site-port) path)
                      :headers (acons "Connection" "close" headers)
                      :force-binary t))))
      (http-protocol:close-http-client client))))

(deftest the-stack-http-client
  ;; each response is reduced to (status body-hash header...) before it is
  ;; asserted on: a failed assertion prints the values it names
  (call-with-client
   (lambda (send)
     (flet ((fetch (path &rest keys)
              (let ((response (apply send path keys)))
                (list :status (http-protocol:response-status response)
                      :hash (sha256-hex (or (http-protocol:response-body response) (octets)))
                      :type (http-protocol:response-header response "content-type")
                      :etag (http-protocol:response-header response "etag")
                      :length (http-protocol:response-header response "content-length")))))
       (let ((hello (fetch "/hello.txt"))
             (hello-hash (sha256-hex (file-content "hello.txt"))))
         (ok (eql 200 (getf hello :status)))
         (ok (equal hello-hash (getf hello :hash)))
         (ok (equal "text/plain; charset=utf-8" (getf hello :type)))
         (ok (equal (strong-etag (file-content "hello.txt")) (getf hello :etag)))
         ;; the validator it got makes the next request a 304
         (let ((again (fetch "/hello.txt"
                             :headers (list (cons "If-None-Match" (getf hello :etag))))))
           (ok (eql 304 (getf again :status)))))
       (let ((wasm (fetch "/main.dart.wasm"))
             (wasm-hash (sha256-hex +wasm+)))
         (ok (equal "application/wasm" (getf wasm :type)))
         (ok (equal wasm-hash (getf wasm :hash))))
       (let ((part (fetch "/big.bin" :headers '(("Range" . "bytes=10-19"))))
             (part-hash (sha256-hex (subseq (pattern-octets 20) 10 20))))
         (ok (eql 206 (getf part :status)))
         (ok (equal part-hash (getf part :hash))))
       (let ((big (fetch "/big.bin"))
             (big-hash (sha256-hex (pattern-octets +big-size+))))
         (ok (eql 200 (getf big :status)))
         (ok (equal big-hash (getf big :hash))))
       (let ((head (fetch "/big.bin" :method :head)))
         (ok (eql 200 (getf head :status)))
         (ok (equal (princ-to-string +big-size+) (getf head :length))))
       (ok (eql 404 (getf (fetch "/nope") :status)))
       (ok (eql 404 (getf (fetch "/.env") :status)))))))

;;; Concurrent connections

(deftest concurrent-connections
  (site)
  (let* ((big-hash (sha256-hex (pattern-octets +big-size+)))
         (failures '())
         (lock (bt2:make-lock))
         (threads
           (loop for worker below 6
                 collect (bt2:make-thread
                          (lambda ()
                            (flet ((check (what ok)
                                     (unless ok
                                       (bt2:with-lock-held (lock) (push what failures)))))
                              (handler-case
                                  (dotimes (round 3)
                                    (let ((wire (http "/big.bin")))
                                      (check :big (and (eql 200 (wire-status wire))
                                                       (equal big-hash
                                                              (sha256-hex (wire-body wire))))))
                                    (let ((wire (http "/hello.txt")))
                                      (check :small (equalp (file-content "hello.txt")
                                                            (wire-body wire))))
                                    (let ((wire (http "/../secret.txt")))
                                      (check :hostile (and (eql 404 (wire-status wire))
                                                           (not (wire-leak-p wire))))))
                                (error (e) (check (princ-to-string e) nil)))))))))
    (mapc #'bt2:join-thread threads)
    (ok (null failures))))
