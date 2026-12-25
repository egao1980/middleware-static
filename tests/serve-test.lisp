;;;; Serving a file: media types, headers, body shapes, HEAD, methods,
;;;; directories and index files, hidden names, cache headers, ETag modes.

(in-package #:middleware-static/tests)

;;; Media types (mime-protocol's GUESS-TYPE; text types get a charset)

(deftest-parametrize media-types
    ((name type)
     ("index.html" "text/html; charset=utf-8")
     ("hello.txt" "text/plain; charset=utf-8")
     ("main.dart.js" "text/javascript; charset=utf-8")
     ("main.dart.mjs" "text/javascript; charset=utf-8")
     ("flutter_service_worker.js" "text/javascript; charset=utf-8")
     ("main.dart.wasm" "application/wasm")
     ("manifest.json" "application/json; charset=utf-8")
     ("assets/style.css" "text/css; charset=utf-8")
     ("assets/logo.svg" "image/svg+xml; charset=utf-8")
     ("assets/pic.png" "image/png")
     ("assets/photo.jpg" "image/jpeg")
     ("favicon.ico" "image/x-icon")
     ("assets/fonts/Roboto.ttf" "font/ttf")
     ("assets/fonts/Inter.woff2" "font/woff2")
     ("noext" "application/octet-stream")
     ("unknown.xyz" "application/octet-stream")
     ;; a compressed file is served as the compressed file it is
     ("app.js.gz" "application/gzip"))
  (dolist (kind *kinds*)
    (let ((reply (request (app (shared-root kind)) (concatenate 'string "/" name))))
      (ok (eql 200 (reply-status reply)))
      (ok (equal type (header reply :content-type)))
      (ok (null (header reply :content-encoding)))
      (ok (equal "nosniff" (header reply :x-content-type-options)))
      (ok (equalp (file-content name) (reply-body reply))))))

;;; These two wait for mime-protocol: 0.6.0 has no type for .map and .otf
;;; (GUESS-TYPE answers NIL). No table here may fill the gap.

(deftest-parametrize media-types-that-need-mime-protocol
    ((name type)
     ("main.dart.js.map" "application/json; charset=utf-8")
     ("assets/fonts/Icons.otf" "font/otf"))
  (let ((reply (request (app (shared-root :memory)) (concatenate 'string "/" name))))
    (ok (eql 200 (reply-status reply)))
    (ok (equal type (header reply :content-type)))))

(defclass typed-handler (static:static-files-handler clack:clack-handler) ())

(defmethod static:static-files-content-type ((handler typed-handler) name)
  (if (string= name "noext")
      "text/x-custom"
      (call-next-method)))

(deftest the-content-type-is-a-generic-function
  (let* ((root (shared-root :memory))
         (handler (make-instance 'typed-handler :static-root root :app (constantly nil)))
         (static (clack:clack-app handler)))
    (ok (equal "text/x-custom" (header (request static "/noext") :content-type)))
    (ok (equal "text/plain; charset=utf-8" (header (request static "/hello.txt") :content-type)))
    ;; the name given is the root-relative name of the file served
    (ok (equal "text/css; charset=utf-8"
               (static:static-files-content-type handler "assets/style.css")))
    (ok (equal "application/wasm" (static:static-files-content-type handler "a/b/c.wasm")))
    (ok (equal "application/octet-stream" (static:static-files-content-type handler "README")))))

;;; The 200

(deftest the-headers-of-a-200
  (let* ((root (dated-memory-tree "hello.txt"))
         (reply (request (app root) "/hello.txt"))
         (content (file-content "hello.txt")))
    (ok (eql 200 (reply-status reply)))
    (ok (equal '(:content-type :content-length :etag :last-modified :accept-ranges
                 :cache-control :x-content-type-options)
               (header-names reply)))
    (ok (equal "text/plain; charset=utf-8" (header reply :content-type)))
    ;; an integer: the Hunchentoot backend refuses a string here
    (ok (eql (length content) (header reply :content-length)))
    (ok (equal (strong-etag content) (header reply :etag)))
    (ok (equal +mtime-date+ (header reply :last-modified)))
    (ok (equal "bytes" (header reply :accept-ranges)))
    (ok (equal "no-cache" (header reply :cache-control)))
    (ok (equal "nosniff" (header reply :x-content-type-options)))
    (ok (equalp content (reply-body reply)))
    (ok (null (reply-refusals reply)))))

(deftest every-header-but-the-length-is-a-string
  (dolist (kind *kinds*)
    (let ((reply (request (app (shared-root kind)) "/assets/app.js")))
      (ok (loop for (name value) on (reply-headers reply) by #'cddr
                always (and (keywordp name)
                            (string= (symbol-name name) (string-upcase (symbol-name name)))
                            (if (eq name :content-length) (integerp value) (stringp value))))))))

(deftest the-etag-is-the-sha-256-of-the-content-on-every-filesystem
  (dolist (kind *kinds*)
    (dolist (name '("hello.txt" "main.dart.wasm" "empty.txt" "assets/app.js"))
      (let ((reply (request (app (shared-root kind)) (concatenate 'string "/" name))))
        (ok (equal (strong-etag (file-content name)) (header reply :etag)))
        (ok (stringp (header reply :last-modified)))))))

;;; Body shapes (file header, BODY)

(deftest a-small-file-is-one-octet-vector
  (dolist (kind *kinds*)
    (let ((reply (request (app (shared-root kind)) "/hello.txt")))
      (ok (eq :vector (reply-shape reply)))
      (ok (equalp (file-content "hello.txt") (reply-body reply))))))

(deftest an-empty-file
  (dolist (kind *kinds*)
    (let ((reply (request (app (shared-root kind)) "/empty.txt")))
      (ok (eql 200 (reply-status reply)))
      (ok (eql 0 (header reply :content-length)))
      (ok (eq :vector (reply-shape reply)))
      (ok (eql 0 (length (reply-body reply))))
      (ok (equal (strong-etag (octets)) (header reply :etag))))))

(deftest-parametrize chunks
    ((size chunk-size shape chunks)
     (1000 1000 :vector '())
     (999 1000 :vector '())
     (1001 1000 :stream '(1000 1))
     (2500 1000 :stream '(1000 1000 500))
     (3000 1000 :stream '(1000 1000 1000))
     (5 1 :stream '(1 1 1 1 1))
     (1 1 :vector '()))
  (let* ((root (make-memory-tree))
         (content (pattern-octets size)))
    (write-file root "blob.bin" content)
    (let ((reply (request (app root :chunk-size chunk-size) "/blob.bin")))
      (ok (eql 200 (reply-status reply)))
      (ok (eql size (header reply :content-length)))
      (ok (eq shape (reply-shape reply)))
      (ok (equal chunks (reply-chunks reply)))
      (ok (equalp content (reply-body reply)))
      (when (eq shape :stream)
        (ok (reply-closed reply))))))

(deftest a-streamed-response-carries-the-headers-of-a-200
  (let* ((root (dated-memory-tree))
         (content (pattern-octets 300)))
    (write-file root "blob.bin" content)
    (pl:set-mtime (child root "blob.bin") +mtime+)
    (let ((reply (request (app root :chunk-size 100) "/blob.bin")))
      (ok (eq :stream (reply-shape reply)))
      (ok (equal '(:content-type :content-length :etag :last-modified :accept-ranges
                   :cache-control :x-content-type-options)
                 (header-names reply)))
      (ok (eql 300 (header reply :content-length)))
      (ok (equal (strong-etag content) (header reply :etag)))
      (ok (equal +mtime-date+ (header reply :last-modified))))))

(deftest a-large-file
  ;; 3 MiB + 17 with the default chunk size, on a memory and on a local tree.
  ;; Octets are compared by hash, outside the assertion: a failed assertion
  ;; prints the values it names.
  (let* ((size (+ (* 3 1024 1024) 17))
         (content (pattern-octets size))
         (content-hash (sha256-hex content))
         (content-etag (strong-etag content))
         (middle-hash (sha256-hex (subseq content 1048570 2097161)))
         (tail-hash (sha256-hex (subseq content (- size 10)))))
    (flet ((check (root)
             (write-file root "big.bin" content)
             (let* ((reply (request (app root) "/big.bin"))
                    (body-hash (sha256-hex (reply-body reply))))
               (ok (eql 200 (reply-status reply)))
               (ok (eql size (header reply :content-length)))
               (ok (eq :stream (reply-shape reply)))
               (ok (every (lambda (n) (<= 1 n 65536)) (reply-chunks reply)))
               (ok (eql size (reduce #'+ (reply-chunks reply))))
               (ok (equal content-hash body-hash))
               (ok (equal content-etag (header reply :etag))))
             ;; a range across chunk borders
             (let* ((reply (request (app root) "/big.bin"
                                    :headers '("range" "bytes=1048570-2097160")))
                    (body-hash (sha256-hex (reply-body reply))))
               (ok (eql 206 (reply-status reply)))
               (ok (equal (format nil "bytes 1048570-2097160/~D" size)
                          (header reply :content-range)))
               (ok (eql 1048591 (header reply :content-length)))
               (ok (every (lambda (n) (<= 1 n 65536)) (reply-chunks reply)))
               (ok (equal middle-hash body-hash)))
             ;; the last octets
             (let* ((reply (request (app root) "/big.bin" :headers '("range" "bytes=-10")))
                    (body-hash (sha256-hex (reply-body reply))))
               (ok (eql 206 (reply-status reply)))
               (ok (eq :vector (reply-shape reply)))
               (ok (eql 10 (header reply :content-length)))
               (ok (equal tail-hash body-hash)))
             ;; HEAD reads nothing and says the length
             (let* ((reply (request (app root) "/big.bin" :method :head))
                    (body-length (length (reply-body reply))))
               (ok (eql 200 (reply-status reply)))
               (ok (eql size (header reply :content-length)))
               (ok (eql 0 body-length)))))
      (testing "memory" (check (make-memory-tree)))
      (testing "local" (with-local-tree (root) (check root))))))

;;; HEAD

(deftest-parametrize head
    ((path)
     ("/hello.txt") ("/") ("/assets/") ("/main.dart.wasm") ("/empty.txt"))
  (dolist (kind *kinds*)
    (let* ((static (app (shared-root kind)))
           (get (request static path))
           (head (request static path :method :head)))
      (ok (eql 200 (reply-status head)))
      (ok (equalp (reply-headers get) (reply-headers head)))
      (ok (eq :vector (reply-shape head)))
      (ok (eql 0 (length (reply-body head)))))))

(deftest head-of-a-file-larger-than-a-chunk
  (let* ((root (make-memory-tree))
         (content (pattern-octets 2500)))
    (write-file root "blob.bin" content)
    (let ((reply (request (app root :chunk-size 1000) "/blob.bin" :method :head)))
      (ok (eql 200 (reply-status reply)))
      (ok (eql 2500 (header reply :content-length)))
      (ok (eq :vector (reply-shape reply)))
      (ok (eql 0 (length (reply-body reply)))))))

(deftest head-ignores-range
  (let ((reply (request (app (shared-root :memory)) "/alpha.txt"
                        :method :head :headers '("range" "bytes=0-4"))))
    (ok (eql 200 (reply-status reply)))
    (ok (eql 26 (header reply :content-length)))
    (ok (null (header reply :content-range)))))

(deftest head-of-what-is-not-served
  (dolist (path '("/nope" "/../secret.txt" "/.env" "/docs/"))
    (let ((reply (request (app (shared-root :memory)) path :method :head)))
      (ok (eql 404 (reply-status reply)))
      (ok (not (leak-p reply))))))

;;; Methods

(deftest-parametrize other-methods-are-not-served
    ((method)
     (:post) (:put) (:delete) (:patch) (:options) (:trace) (:connect) (:propfind))
  (dolist (path '("/hello.txt" "/" "/nope" "/../secret.txt" "/.env"))
    (let ((reply (request (app (shared-root :memory)) path :method method)))
      (testing (format nil "~A ~A" method path)
        (ok (eql 405 (reply-status reply)))
        (ok (equal "GET, HEAD" (header reply :allow)))
        (ok (null (header reply :etag)))
        (ok (not (search "hello, static world" (body-string reply))))
        (ok (not (leak-p reply)))
        ;; nothing is signalled: the request never was a file request
        (ok (null (reply-refusals reply)))))))

;;; Directories and index files

(deftest-parametrize directories
    ((path status served-name location)
     ("/" 200 "index.html" nil)
     ("/assets/" 200 "assets/index.html" nil)
     ("/my%20dir/" 200 "my dir/index.html" nil)
     ("/evil.example/" 200 "evil.example/index.html" nil)
     ;; no trailing slash: a redirect, so relative links in the page resolve
     ("/assets" 308 nil "/assets/")
     ("/assets?x=1&y=2" 308 nil "/assets/?x=1&y=2")
     ("/my%20dir" 308 nil "/my%20dir/")
     ("/evil.example" 308 nil "/evil.example/")
     ("/%61ssets" 308 nil "/assets/")              ; rebuilt from the decoded name
     ;; a directory with no index file: nothing, and never a listing
     ("/docs/" 404 nil nil)
     ("/docs" 404 nil nil)
     ("/assets/fonts/" 404 nil nil)
     ("/assets/fonts" 404 nil nil)
     ;; an index file is a file
     ("/index.html" 200 "index.html" nil)
     ("/index.html/" 404 nil nil))
  (dolist (kind *kinds*)
    (let ((reply (request (app (shared-root kind)) path)))
      (testing (format nil "~S on the ~(~A~) filesystem" path kind)
        (ok (eql status (reply-status reply)))
        (ok (equal location (header reply :location)))
        (ok (null (reply-refusals reply)))
        (ok (not (search "readme.txt" (body-string reply))))
        (ok (not (search "Roboto" (body-string reply))))
        (when served-name
          (ok (equalp (file-content served-name) (reply-body reply)))
          (ok (equal "text/html; charset=utf-8" (header reply :content-type))))
        (when (eql status 308)
          (ok (eql 0 (length (reply-body reply)))))))))

(deftest a-redirect-never-leaves-the-site
  ;; "evil.example" is a directory of the tree with an index file
  (dolist (path '("//evil.example" "//evil.example/" "/%2f%2fevil.example" "/%2Fevil.example"
                  "/\\evil.example" "/%5cevil.example" "/%5Cevil.example/" "///evil.example"
                  "/.//evil.example" "/assets/..//evil.example"))
    (dolist (kind *kinds*)
      (let ((reply (request (app (shared-root kind)) path)))
        (testing path
          (ok (eql 404 (reply-status reply)))
          (ok (null (header reply :location)))))))
  ;; and a redirect that is given starts with one slash only
  (dolist (path '("/assets" "/evil.example" "/my%20dir"))
    (let ((location (header (request (app (shared-root :memory)) path) :location)))
      (ok (and (stringp location) (> (length location) 1)
               (char= #\/ (char location 0))
               (char/= #\/ (char location 1))
               (not (find #\\ location)))))))

(deftest the-redirect-under-a-prefix
  (let ((static (app (shared-root :memory) :prefix "/static")))
    (ok (equal "/static/" (header (request static "/static") :location)))
    (ok (eql 308 (reply-status (request static "/static"))))
    (ok (equal "/static/assets/" (header (request static "/static/assets") :location)))
    (ok (equal "/static/?a=b" (header (request static "/static?a=b") :location)))
    (ok (equal "/static/assets/" (header (request static "/%73tatic/assets") :location)))))

(deftest the-index-option
  (let ((root (shared-root :memory)))
    (testing "a list is tried in order"
      (ok (equalp (file-content "hello.txt")
                  (reply-body (request (app root :index '("hello.txt" "index.html")) "/"))))
      (ok (equalp (file-content "index.html")
                  (reply-body (request (app root :index '("home.htm" "index.html")) "/"))))
      ;; "hello.txt" is not in assets/: the next name is taken there
      (ok (equalp (file-content "assets/index.html")
                  (reply-body (request (app root :index '("hello.txt" "index.html"))
                                       "/assets/")))))
    (testing "one name"
      (ok (equalp (file-content "hello.txt")
                  (reply-body (request (app root :index "hello.txt") "/"))))
      (ok (eql 404 (reply-status (request (app root :index "hello.txt") "/assets/")))))
    (testing "none"
      (ok (eql 404 (reply-status (request (app root :index nil) "/"))))
      (ok (eql 404 (reply-status (request (app root :index nil) "/assets"))))
      (ok (eql 200 (reply-status (request (app root :index nil) "/index.html")))))
    (testing "the content type and the cache name are the index file's"
      (let ((reply (request (app root :index "hello.txt"
                                      :cache-control (lambda (name) name))
                            "/")))
        (ok (equal "text/plain; charset=utf-8" (header reply :content-type)))
        (ok (equal "hello.txt" (header reply :cache-control)))))
    (testing "a hidden index file is not served"
      (let ((reply (request (app root :index '(".env" "index.html")) "/")))
        (ok (eql 200 (reply-status reply)))
        (ok (equalp (file-content "index.html") (reply-body reply))))
      (let ((reply (request (app root :index ".env") "/")))
        (ok (eql 404 (reply-status reply)))
        (ok (not (leak-p reply)))))
    (testing "a directory named like an index file is not one"
      (ok (eql 404 (reply-status (request (app root :index "assets") "/")))))))

;;; Hidden names

(deftest hidden-names-are-shown-on-request
  (dolist (kind *kinds*)
    (let ((shown (app (shared-root kind) :hidden t))
          (hidden (app (shared-root kind))))
      (dolist (path '("/.env" "/.git/config" "/assets/.hidden.js" "/.well-known/x.txt"))
        (let ((reply (request shown path)))
          (ok (eql 200 (reply-status reply)))
          (ok (equalp (utf8 +hidden-marker+) (reply-body reply)))
          (ok (null (reply-refusals reply))))
        (ok (eql 404 (reply-status (request hidden path)))))
      ;; showing hidden names shows nothing outside the root
      (dolist (path '("/../secret.txt" "/..%2fsecret.txt" "/.env." "/.env::$DATA"))
        (let ((reply (request shown path)))
          (ok (eql 404 (reply-status reply)))
          (ok (not (leak-p reply))))))))

(deftest a-hidden-name-answers-like-a-missing-one
  (let* ((static (app (shared-root :memory)))
         (hidden (request static "/.env"))
         (missing (request static "/nope.txt"))
         (refused (request static "/../secret.txt")))
    (ok (eql 404 (reply-status hidden)))
    (ok (equalp (reply-headers missing) (reply-headers hidden)))
    (ok (equalp (reply-body missing) (reply-body hidden)))
    (ok (equalp (reply-headers missing) (reply-headers refused)))
    (ok (equalp (reply-body missing) (reply-body refused)))))

;;; Cache-Control

(deftest cache-control
  (let ((root (shared-root :memory)))
    (testing "the default"
      (ok (equal "no-cache" (header (request (app root) "/hello.txt") :cache-control))))
    (testing "a string"
      (ok (equal "public, max-age=3600"
                 (header (request (app root :cache-control "public, max-age=3600") "/hello.txt")
                         :cache-control))))
    (testing "none"
      (let ((reply (request (app root :cache-control nil) "/hello.txt")))
        (ok (eql 200 (reply-status reply)))
        (ok (not (member :cache-control (header-names reply))))))
    (testing "a function of the name served"
      (let* ((seen '())
             (static (app root :cache-control
                          (lambda (name)
                            (push name seen)
                            (cond ((string= name "index.html") "no-cache")
                                  ((string= name "flutter_service_worker.js") "no-cache")
                                  ((string= name "noext") nil)
                                  (t "public, max-age=31536000, immutable"))))))
        (ok (equal "no-cache" (header (request static "/") :cache-control)))
        (ok (equal "no-cache" (header (request static "/flutter_service_worker.js")
                                      :cache-control)))
        (ok (equal "public, max-age=31536000, immutable"
                   (header (request static "/assets/app.js") :cache-control)))
        (ok (equal "public, max-age=31536000, immutable"
                   (header (request static "/main.dart.wasm") :cache-control)))
        (ok (not (member :cache-control (header-names (request static "/noext")))))
        (ok (subsetp '("index.html" "flutter_service_worker.js" "assets/app.js"
                       "main.dart.wasm" "noext")
                     seen :test #'string=))
        ;; not called for what is not served
        (setf seen '())
        (request static "/nope")
        (request static "/.env")
        (request static "/assets")
        (ok (null seen))))))

;;; ETag modes

(deftest the-content-etag-follows-the-content
  ;; same size, same modification time, other octets: another ETag
  (let* ((root (dated-memory-tree "hello.txt"))
         (static (app root))
         (before (request static "/hello.txt"))
         (new (utf8 "HELLO, STATIC WORLD")))
    (assert (= (length new) (length (file-content "hello.txt"))))
    (pl:write-bytes (child root "hello.txt") new)
    (assert (pl:set-mtime (child root "hello.txt") +mtime+))
    (let ((after (request static "/hello.txt")))
      (ok (equal (header before :last-modified) (header after :last-modified)))
      (ok (equal (header before :content-length) (header after :content-length)))
      (ok (equal (strong-etag new) (header after :etag)))
      (ok (string/= (header before :etag) (header after :etag)))
      (ok (equalp new (reply-body after))))))

(deftest the-stat-etag
  (let* ((root (dated-memory-tree "alpha.txt" "hello.txt"))
         (static (app root :etag :stat))
         (reply (request static "/alpha.txt")))
    ;; W/"<mtime in Unix seconds>-<size>", both lowercase hex
    (ok (equal (format nil "W/\"~(~X~)-~(~X~)\"" +mtime-unix+ 26) (header reply :etag)))
    (ok (equal "W/\"2ebc98a1-1a\"" (header reply :etag)))
    (ok (equal +mtime-date+ (header reply :last-modified)))
    (ok (equal (format nil "W/\"~(~X~)-~(~X~)\"" +mtime-unix+ 19)
               (header (request static "/hello.txt") :etag)))
    ;; it follows the modification time
    (assert (pl:set-mtime (child root "alpha.txt") (+ +mtime+ 60)))
    (ok (equal (format nil "W/\"~(~X~)-~(~X~)\"" (+ +mtime-unix+ 60) 26)
               (header (request static "/alpha.txt") :etag)))))

(deftest no-etag
  (let* ((root (dated-memory-tree "alpha.txt"))
         (reply (request (app root :etag nil) "/alpha.txt")))
    (ok (eql 200 (reply-status reply)))
    (ok (equal '(:content-type :content-length :last-modified :accept-ranges
                 :cache-control :x-content-type-options)
               (header-names reply)))
    (ok (equal +mtime-date+ (header reply :last-modified)))))

;;; Files that change under the server

(deftest a-file-that-vanishes-and-comes-back
  (let* ((root (make-memory-tree))
         (static (app root))
         (first (request static "/hello.txt")))
    (ok (eql 200 (reply-status first)))
    (pl:unlink (child root "hello.txt"))
    (let ((gone (request static "/hello.txt")))
      (ok (eql 404 (reply-status gone)))
      (ok (null (reply-refusals gone))))
    ;; a validator for the old content does not make a missing file a 304
    (ok (eql 404 (reply-status
                  (request static "/hello.txt"
                           :headers (list "if-none-match" (header first :etag))))))
    (ok (eql 404 (reply-status
                  (request static "/hello.txt" :headers '("if-none-match" "*")))))
    (write-file root "hello.txt" "back, with other content")
    (let ((back (request static "/hello.txt"
                         :headers (list "if-none-match" (header first :etag)))))
      (ok (eql 200 (reply-status back)))
      (ok (equalp (utf8 "back, with other content") (reply-body back)))
      (ok (equal (strong-etag (utf8 "back, with other content")) (header back :etag))))))

(deftest a-directory-that-loses-its-index
  (let* ((root (make-memory-tree))
         (static (app root)))
    (ok (eql 308 (reply-status (request static "/assets"))))
    (pl:unlink (child root "assets/index.html"))
    (ok (eql 404 (reply-status (request static "/assets"))))
    (ok (eql 404 (reply-status (request static "/assets/"))))
    (ok (eql 200 (reply-status (request static "/assets/app.js"))))))

(deftest a-root-that-does-not-exist-serves-nothing
  (let* ((fs (pl:make-memory-filesystem))
         (static (app (pl:path "/nowhere/" :filesystem fs :directory t))))
    (dolist (path '("/" "/hello.txt" "/a/b"))
      (let ((reply (request static path)))
        (ok (eql 404 (reply-status reply)))
        (ok (null (reply-refusals reply)))))))

;;; The root as a pathname or a string

(deftest the-root-as-a-pathname-or-a-namestring
  (with-local-tree (root)
    (let ((pathname (pl:path-pathname root)))
      (dolist (designator (list root
                                (uiop:ensure-directory-pathname pathname)
                                (namestring (uiop:ensure-directory-pathname pathname))))
        (let ((reply (request (app designator) "/assets/app.js")))
          (ok (eql 200 (reply-status reply)))
          (ok (equalp (file-content "assets/app.js") (reply-body reply))))
        (let ((reply (request (app designator) "/../secret.txt")))
          (ok (eql 404 (reply-status reply)))
          (ok (not (leak-p reply))))))))

;;; Concurrent requests

(deftest concurrent-requests
  ;; BORDEAUX-THREADS (API 1) threads: a bt2 thread ends on any condition
  ;; signalled in it, the refusal included
  (let* ((static (app (shared-root :memory)))
         (cases '(("/hello.txt" 200 "hello.txt")
                  ("/assets/app.js" 200 "assets/app.js")
                  ("/" 200 "index.html")
                  ("/main.dart.wasm" 200 "main.dart.wasm")
                  ("/.env" 404 nil)
                  ("/../secret.txt" 404 nil)
                  ("/nope" 404 nil)))
         (failures '())
         (lock (bordeaux-threads:make-lock))
         (threads
           (loop for worker below 8
                 collect (bordeaux-threads:make-thread
                          (lambda ()
                            (dotimes (round 20)
                              (loop for (path status name) in cases
                                    do (let ((reply (handler-case (request static path)
                                                      (error (e) e))))
                                         (unless (and (reply-p reply)
                                                      (eql status (reply-status reply))
                                                      (not (leak-p reply))
                                                      (or (null name)
                                                          (equalp (file-content name)
                                                                  (reply-body reply))))
                                           (bordeaux-threads:with-lock-held (lock)
                                             (push (list path reply) failures)))))))))))
    (mapc #'bordeaux-threads:join-thread threads)
    (ok (null failures))))
