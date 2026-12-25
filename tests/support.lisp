;;;; Test support: the served tree on three filesystems, Clack envs, replies.
;;;;
;;;; The tree lives in a directory named "www". Beside it, outside the root,
;;;; are files holding marker strings; inside it are hidden files holding
;;;; another marker. No response may ever carry a marker (LEAK-P).

(in-package #:middleware-static/tests)

(defvar *sink* nil "Keeps a call whose value is unused from being deleted.")

(defparameter +outside-marker+ "OUTSIDE-SECRET-7f3a")
(defparameter +sibling-marker+ "SIBLING-SECRET-5d0e")
(defparameter +hidden-marker+ "HIDDEN-SECRET-91c2")
(defparameter +odd-marker+ "ODD-NAME-SECRET-c4b8")

(defun markers ()
  (list +outside-marker+ +sibling-marker+ +hidden-marker+ +odd-marker+))

(defun octets (&rest bytes)
  (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))

(defun utf8 (string)
  (coerce (pl:utf8-encode string) '(simple-array (unsigned-byte 8) (*))))

(defun content-octets (content)
  (if (stringp content) (utf8 content) content))

(defun pattern-octets (size)
  "SIZE octets that differ along the file, so a wrong offset shows."
  (let ((v (make-array size :element-type '(unsigned-byte 8))))
    (dotimes (i size v)
      (setf (aref v i) (mod (+ (* i 7) (ash i -8) (ash i -16)) 256)))))

(defparameter +alphabet+ "abcdefghijklmnopqrstuvwxyz")

(defparameter +wasm+ (octets 0 97 115 109 1 0 0 0))

(defun tree-files ()
  "(name . content) of every file in the served tree, names relative to the root."
  `(("index.html" . "<!doctype html><title>home</title>")
    ("hello.txt" . "hello, static world")
    ("alpha.txt" . ,+alphabet+)
    ("empty.txt" . "")
    ("longfilename.html" . "<p>long name</p>")
    ("sp ace.txt" . "a space in the name")
    ("café.txt" . "a non-ASCII name")
    ("a+b.txt" . "a plus in the name")
    ("100%.txt" . "a percent sign in the name")
    ("noext" . "no extension")
    ("unknown.xyz" . "an unknown extension")
    ("app.js.gz" . ,(octets 31 139 8 0 0 0 0 0))
    ("favicon.ico" . ,(octets 0 0 1 0 1 0))
    ("manifest.json" . "{\"name\":\"app\"}")
    ("flutter_service_worker.js" . "self.addEventListener('install',()=>{});")
    ("flutter_bootstrap.js" . "_flutter.loader.load();")
    ("main.dart.js" . "(function dartProgram(){})();")
    ("main.dart.mjs" . "export const instantiate = 1;")
    ("main.dart.js.map" . "{\"version\":3}")
    ("main.dart.wasm" . ,+wasm+)
    ("assets/index.html" . "<!doctype html><title>assets</title>")
    ("assets/app.js" . "console.log('app');")
    ("assets/style.css" . "body{margin:0}")
    ("assets/logo.svg" . "<svg xmlns=\"http://www.w3.org/2000/svg\"/>")
    ("assets/pic.png" . ,(octets 137 80 78 71 13 10 26 10))
    ("assets/photo.jpg" . ,(octets 255 216 255 224))
    ("assets/fonts/Roboto.ttf" . ,(octets 0 1 0 0))
    ("assets/fonts/Icons.otf" . ,(octets 79 84 84 79))
    ("assets/fonts/Inter.woff2" . ,(octets 119 79 70 50))
    ("docs/readme.txt" . "a directory with no index file")
    ("my dir/index.html" . "<!doctype html><title>my dir</title>")
    ("evil.example/index.html" . "<!doctype html><title>not evil</title>")
    (".env" . ,+hidden-marker+)
    (".secretenv" . ,+hidden-marker+)
    (".git/config" . ,+hidden-marker+)
    (".well-known/x.txt" . ,+hidden-marker+)
    ("assets/.hidden.js" . ,+hidden-marker+)))

(defun outside-files ()
  "(name . content) of the files beside the root: names relative to its parent."
  `(("secret.txt" . ,+outside-marker+)
    ("www-secret/leak.txt" . ,+sibling-marker+)
    ("wwwleak.txt" . ,+sibling-marker+)))

(defun odd-files ()
  "Files a memory filesystem can hold and Windows cannot: inside the root, and
never to be served (file header, rule 3)."
  `(("trail." . ,+odd-marker+)
    ("space " . ,+odd-marker+)
    ("a:b" . ,+odd-marker+)
    ("back\\slash.txt" . ,+odd-marker+)))

(defun file-content (name)
  "The octets of the tree's file NAME."
  (let ((entry (assoc name (tree-files) :test #'string=)))
    (assert entry () "no file ~S in the test tree" name)
    (content-octets (cdr entry))))

(defun split-name (name)
  (uiop:split-string name :separator "/"))

(defun child (directory name)
  "The PATH of NAME (/ separators) under the PATH DIRECTORY."
  (apply #'pl:join directory (split-name name)))

(defun write-file (directory name content)
  (let ((path (child directory name)))
    (pl:mkdir (pl:parent path))
    (pl:write-bytes path (content-octets content))
    path))

(defun populate (base)
  "Write the tree under BASE/www and the outside files under BASE. → the root."
  (let ((root (pl:join base "www")))
    (pl:mkdir root)
    (loop for (name . content) in (tree-files) do (write-file root name content))
    (loop for (name . content) in (outside-files) do (write-file base name content))
    root))

(defun make-memory-tree (&key odd)
  "A fresh memory filesystem holding the tree. → the root PATH."
  (let* ((fs (pl:make-memory-filesystem))
         (base (pl:path "/srv/" :filesystem fs :directory t))
         (root (progn (pl:mkdir base) (populate base))))
    (when odd
      (loop for (name . content) in (odd-files)
            do (pl:write-bytes (pl:join root name) (content-octets content))))
    root))

(defun make-zip-tree ()
  "A zip filesystem holding the tree under www/. → the root PATH."
  (let* ((entries (append
                   (loop for (name . content) in (tree-files)
                         collect (list (concatenate 'string "www/" name)
                                       (content-octets content)))
                   (loop for (name . content) in (outside-files)
                         collect (list name (content-octets content)))))
         (fs (pl:make-zip-filesystem "middleware-static-tests.zip"
                                     :bytes (pl:write-zip-bytes entries) :cache nil)))
    (pl:path "/www/" :filesystem fs :directory t)))

(defun make-local-tree ()
  "A new temporary directory holding the tree. → (values root base); the caller
removes BASE (PL:RMTREE)."
  (let ((base (pl:make-temp-directory)))
    (values (populate base) base)))

(defmacro with-local-tree ((root &optional (base (gensym "BASE"))) &body body)
  `(multiple-value-bind (,root ,base) (make-local-tree)
     (declare (ignorable ,base))
     (unwind-protect (progn ,@body)
       (pl:rmtree ,base))))

;;; Shared, read-only trees: built on first use, removed by the suite's teardown.

(defparameter *kinds* '(:memory :local :zip))

(defvar *shared* '() "kind → (root . base) of the trees no test changes.")

(defun shared-root (kind)
  (let ((entry (getf *shared* kind)))
    (unless entry
      (setf entry (ecase kind
                    (:memory (cons (make-memory-tree) nil))
                    (:odd (cons (make-memory-tree :odd t) nil))
                    (:zip (cons (make-zip-tree) nil))
                    (:local (multiple-value-bind (root base) (make-local-tree)
                              (cons root base))))
            (getf *shared* kind) entry))
    (car entry)))

(defun remove-shared-trees ()
  (loop for (nil entry) on *shared* by #'cddr
        when (cdr entry) do (pl:rmtree (cdr entry)))
  (setf *shared* '()))

(defvar *cleanups* '() "Functions of no arguments the suite's teardown calls once.")

(teardown
 (loop while *cleanups* do (funcall (pop *cleanups*)))
 (remove-shared-trees))

;;; Requests

(defun lenient-path (path)
  "What a server puts in :PATH-INFO: the path decoded its own way."
  (handler-case (encoding-protocol:percent-decode path :lenient t)
    (error () path)))

(defun env (uri &key (method :get) headers)
  "A Clack env for URI (path and query). HEADERS: a plist of lowercase names and
values."
  (let ((table (make-hash-table :test #'equal))
        (q (position #\? uri)))
    (loop for (name value) on headers by #'cddr do (setf (gethash name table) value))
    (list :request-method method
          :request-uri uri
          :path-info (lenient-path (subseq uri 0 q))
          :query-string (and q (subseq uri (1+ q)))
          :url-scheme "http"
          :server-name "127.0.0.1"
          :server-port 8080
          :headers table)))

(defun clack-request (uri &rest env-keys)
  (make-instance 'clack:clack-request :env (apply #'env uri env-keys)))

(defstruct reply
  status headers body
  (shape nil)                           ; :vector, :list or :stream
  (chunks '())                          ; sizes of the vectors a stream wrote
  (closed nil)                          ; a stream closed its writer
  (refusals '())                        ; reasons of STATIC-REQUEST-REFUSED, in order
  (conditions '()))                     ; those conditions

(defmethod print-object ((reply reply) stream)
  ;; a failed assertion prints its values: never megabytes of body
  (print-unreadable-object (reply stream :type t)
    (format stream "~S ~S body: ~:[~S~;~D octets~] ~S~@[ chunks ~S~]~@[ refused ~S~]"
            (reply-status reply) (reply-headers reply)
            (> (length (reply-body reply)) 64)
            (if (> (length (reply-body reply)) 64) (length (reply-body reply)) (reply-body reply))
            (reply-shape reply) (reply-chunks reply) (reply-refusals reply))))

(defun join-octets (parts)
  (let ((out (make-array (reduce #'+ parts :key #'length) :element-type '(unsigned-byte 8)))
        (at 0))
    (dolist (part parts out)
      (replace out part :start1 at)
      (incf at (length part)))))

(defun realise (response reply)
  "Fill REPLY from a Clack RESPONSE of any shape."
  (etypecase response
    (function
     (let ((parts '()))
       (funcall response
                (lambda (head)
                  (setf (reply-status reply) (first head)
                        (reply-headers reply) (second head))
                  (lambda (chunk &key (start 0) end close)
                    (when chunk
                      (let ((part (subseq (content-octets chunk) start end)))
                        (push part parts)
                        (push (length part) (reply-chunks reply))))
                    (when close (setf (reply-closed reply) t)))))
       (setf (reply-shape reply) :stream
             (reply-chunks reply) (nreverse (reply-chunks reply))
             (reply-body reply) (join-octets (nreverse parts)))))
    (cons
     (destructuring-bind (status headers &optional body) response
       (setf (reply-status reply) status
             (reply-headers reply) headers)
       (etypecase body
         (list (setf (reply-shape reply) :list
                     (reply-body reply) (join-octets (mapcar #'content-octets body))))
         (vector (setf (reply-shape reply) :vector
                       (reply-body reply) (content-octets body)))))))
  reply)

(defun call-app (app env)
  "The REPLY of the Clack APP to ENV, with the refusals signalled on the way."
  (let ((reply (make-reply)))
    (handler-bind ((static:static-request-refused
                     (lambda (condition)
                       (push condition (reply-conditions reply))
                       (push (static:static-request-refused-reason condition)
                             (reply-refusals reply)))))
      (realise (funcall app env) reply))
    (setf (reply-refusals reply) (nreverse (reply-refusals reply))
          (reply-conditions reply) (nreverse (reply-conditions reply)))
    reply))

(defun request (app uri &rest env-keys)
  (call-app app (apply #'env uri env-keys)))

(defun app (root &rest options)
  (apply #'static:static-files-app root options))

(defun header (reply name)
  "The value of the header NAME (a keyword) of REPLY, or NIL."
  (loop for (key value) on (reply-headers reply) by #'cddr
        when (string-equal key name) return value))

(defun header-names (reply)
  (loop for (key nil) on (reply-headers reply) by #'cddr collect key))

(defun body-string (reply)
  (pl:utf8-decode (reply-body reply)))

(defun contains-octets-p (needle haystack)
  (search needle haystack))

(defun leak-p (reply)
  "True when REPLY carries a marker, in its body or in a header."
  (let ((headers (format nil "~{~A~^ ~}" (reply-headers reply))))
    (some (lambda (marker)
            (or (contains-octets-p (utf8 marker) (reply-body reply))
                (search marker headers)))
          (markers))))

(defun sha256-hex (octets)
  "Lowercase hex SHA-256 of OCTETS (pathlib's, without its \"sha256:\" prefix)."
  (subseq (pl:octets-hash octets) 7))

(defun strong-etag (octets)
  (format nil "\"~A\"" (sha256-hex octets)))

(defun windows-p ()
  (uiop:os-windows-p))

;;; A fixed modification time: Sun, 06 Nov 1994 08:49:37 GMT.

(defparameter +mtime+ (encode-universal-time 37 49 8 6 11 1994 0))
(defparameter +mtime-date+ "Sun, 06 Nov 1994 08:49:37 GMT")
(defparameter +mtime-unix+ 784111777)

(defun dated-memory-tree (&rest names)
  "A fresh memory tree whose files NAMES (default: all) were modified at +MTIME+."
  (let ((root (make-memory-tree)))
    (dolist (name (or names (mapcar #'car (tree-files))) root)
      (assert (pl:set-mtime (child root name) +mtime+)))))
