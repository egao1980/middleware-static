;;;; What the independent review of 0.1.0 found (its ids in the section
;;;; comments): files that change while they are served, validators and bodies
;;;; from one view of a file, the redirect's query, a relative root, and the
;;;; option checks.

(in-package #:middleware-static/tests)

;;; A filesystem that tells what is done to blob.bin, and lets a test change the
;;; file between two of those calls

(defclass watched-filesystem (pl:memory-filesystem)
  ((calls :initform '() :accessor watched-calls)
   (hook :initform nil :accessor watched-hook))
  (:documentation "A memory filesystem that records the :STAT, :HASH, :OPEN and
:READ calls on \"blob.bin\" (latest first) and calls HOOK, a function of the
call and :BEFORE or :AFTER, around each."))

(defvar *watching* t "NIL while a hook runs: its own calls are not watched.")

(defun watch (fs call name function)
  (flet ((hook (moment)
           (let ((*watching* nil))
             (when (watched-hook fs) (funcall (watched-hook fs) call moment)))))
    (cond ((and *watching* (search "blob.bin" (format nil "~A" name)))
           (push call (watched-calls fs))
           (hook :before)
           (multiple-value-prog1 (let ((*watching* nil)) (funcall function))
             (hook :after)))
          (t (funcall function)))))

(defmethod pl:fs-stat-beneath :around ((fs watched-filesystem) root relative)
  (declare (ignore root))
  (watch fs :stat relative (lambda () (call-next-method))))

(defmethod pl:fs-content-hash :around ((fs watched-filesystem) pathname)
  (watch fs :hash pathname (lambda () (call-next-method))))

(defmethod pl:fs-open-beneath :around ((fs watched-filesystem) root relative)
  (declare (ignore root))
  (watch fs :open relative (lambda () (call-next-method))))

(defmethod pl:fs-read-range :around ((fs watched-filesystem) pathname start end)
  (declare (ignore start end))
  (watch fs :read pathname (lambda () (call-next-method))))

(defmethod pl:fs-read-bytes :around ((fs watched-filesystem) pathname)
  (watch fs :read pathname (lambda () (call-next-method))))

(defun watched-tree (content)
  "A memory tree with blob.bin holding CONTENT, modified at +MTIME+. → the root
PATH and its WATCHED-FILESYSTEM."
  (let* ((root (make-memory-tree))
         (fs (change-class (pl:path-filesystem root) 'watched-filesystem)))
    (write-file root "blob.bin" content)
    (assert (pl:set-mtime (child root "blob.bin") +mtime+))
    (setf (watched-calls fs) '())
    (values root fs)))

(defun reads (fs)
  "The calls on blob.bin that read its octets, in order."
  (reverse (remove :stat (watched-calls fs))))

;;; H1: a file that becomes shorter while it is streamed

(defun stream-shrinking (root size &rest headers)
  "GET blob.bin from ROOT in chunks of 1000 octets; after the first chunk the file
is cut to SIZE octets. → :RETURNED or :SIGNALLED, the octets written and the
Content-Length."
  (let* ((response (funcall (app root :chunk-size 1000) (env "/blob.bin" :headers headers)))
         (written 0)
         (declared nil)
         (outcome
           (handler-case
               (progn
                 (funcall response
                          (lambda (head)
                            (setf declared (getf (second head) :content-length))
                            (lambda (chunk &key (start 0) end close)
                              (declare (ignore close))
                              (when chunk
                                (when (zerop written)
                                  (write-file root "blob.bin" (pattern-octets size)))
                                (incf written (- (or end (length chunk)) start))))))
                 :returned)
             (error () :signalled))))
    (values outcome written declared)))

(deftest-parametrize a-streamed-file-that-shrinks-is-an-error
    ((size headers)
     (0 '())
     (500 '())
     (1000 '())
     (1700 '())
     (2999 '())
     (1700 '("range" "bytes=100-2899")))
  (flet ((check (root)
           (write-file root "blob.bin" (pattern-octets 3000))
           (multiple-value-bind (outcome written declared)
               (apply #'stream-shrinking root size headers)
             (ok (< written declared))
             (ok (eq :signalled outcome)))))
    (testing "memory" (check (make-memory-tree)))
    (testing "local" (with-local-tree (root) (check root)))))

(defun converse (port text &key (timeout 5))
  "Send TEXT to 127.0.0.1:PORT. → the octets the server answers, and how that
ended: :CLOSED (by the server, a reset included) or :TIMEOUT."
  (let ((stream (io-socket:socket-connect "127.0.0.1" port :connect-timeout timeout
                                                         :read-timeout timeout
                                                         :write-timeout timeout))
        (octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer t)))
    (unwind-protect
         (let ((ending (handler-case
                           (progn (write-sequence (ascii text) stream)
                                  (finish-output stream)
                                  (loop for octet = (read-byte stream nil nil)
                                        while octet do (vector-push-extend octet octets))
                                  :closed)
                         (io-socket:io-timeout () :timeout)
                         (error () :closed))))
           (values (coerce octets '(simple-array (unsigned-byte 8) (*))) ending))
      (ignore-errors (close stream)))))

(deftest a-short-body-closes-the-connection
  ;; The Cache-Control function is the writer: it runs after the file's stat and
  ;; before its body is sent.
  (with-local-tree (root)
    (let* ((size 300000)
           (token (fresh-token))
           (static (app root :cache-control
                        (lambda (name)
                          (when (string= name "big.bin")
                            (write-file root "big.bin" (pattern-octets 100000)))
                          "no-cache")))
           (server (server:serve (lambda (env)
                                   (if (equal (getf env :path-info) "/ws")
                                       (list 200 '(:content-type "text/plain") (list token))
                                       (funcall static env)))
                                 :host "127.0.0.1" :port 0))
           (port (server:server-port server))
           (host (format nil "Host: 127.0.0.1:~D" port))
           (big (crlf-lines "GET /big.bin HTTP/1.1" host))
           (last (crlf-lines "GET /ws HTTP/1.1" host "Connection: close")))
      (unwind-protect
           (progn
             (testing "the server is this test's"
               (ok (search token (latin1 (converse port last)))))
             (dolist (text (list big (concatenate 'string big last)))
               (testing (if (eq text big) "alone" "with a second request behind it")
                 (write-file root "big.bin" (pattern-octets size))
                 (multiple-value-bind (octets ending) (converse port text)
                   (let ((count (length octets))
                         (second-answer (search token (latin1 octets))))
                     (ok (< count size))
                     (ok (eq :closed ending))
                     (ok (null second-answer)))))))
        (server:stop server)))))

;;; M1: the validator and the body are one view of the file

(defun check-one-view (reply contents)
  "REPLY is a 200 with one of CONTENTS, whole, under the ETag of just that."
  (let ((body (reply-body reply)))
    (ok (eql 200 (reply-status reply)))
    (let ((complete (and (member body contents :test #'equalp) t))
          (length (length body))
          (etag (strong-etag body)))
      (ok complete)
      (ok (eql length (header reply :content-length)))
      (ok (equal etag (header reply :etag))))))

(deftest-parametrize a-file-changed-between-two-calls
    ((size new-size call moment)
     ;; one octet vector
     (400 700 :stat :after)
     (400 250 :stat :after)
     (400 400 :open :before)
     (400 700 :open :before)
     (400 250 :open :before)
     ;; streamed
     (3000 3500 :hash :before)
     (3000 3000 :hash :after)
     (3000 3500 :hash :after)
     (3000 2500 :hash :after)
     (3000 700 :hash :after))
  (let ((old (pattern-octets size))
        (new (reverse (pattern-octets new-size))))
    (multiple-value-bind (root fs) (watched-tree old)
      (setf (watched-hook fs)
            (lambda (this-call this-moment)
              (when (and (eq call this-call) (eq moment this-moment))
                (setf (watched-hook fs) nil)
                (write-file root "blob.bin" new))))
      (check-one-view (request (app root :chunk-size 1000) "/blob.bin") (list old new)))))

(deftest-parametrize a-file-that-never-holds-still-is-not-served
    ((size call)
     (400 :open)
     (3000 :hash))
  (multiple-value-bind (root fs) (watched-tree (pattern-octets size))
    (let ((length size))
      (setf (watched-hook fs)
            (lambda (this-call moment)
              (when (and (eq call this-call) (eq moment :before))
                (write-file root "blob.bin" (pattern-octets (incf length)))))))
    (let ((reply (request (app root :chunk-size 1000) "/blob.bin")))
      (ok (eql 404 (reply-status reply)))
      (ok (null (reply-refusals reply))))))

(deftest a-small-file-is-read-once
  (dolist (headers '(() ("range" "bytes=5-9")))
    (multiple-value-bind (root fs) (watched-tree (pattern-octets 400))
      (let ((reply (request (app root) "/blob.bin" :headers headers)))
        (ok (member (reply-status reply) '(200 206)))
        (ok (equal (strong-etag (pattern-octets 400)) (header reply :etag)))
        (ok (equal '(:open) (reads fs)))))))

;;; M2: a 416 reads nothing

(deftest-parametrize a-416-does-not-read-the-file
    ((size headers)
     (400 '("range" "bytes=400-"))
     (3000 '("range" "bytes=999999999999-"))
     (3000 '("range" "bytes=-0"))
     (3000 (list "range" "bytes=3000-" "if-range" +mtime-date+))
     (3000 '("range" "bytes=3000-"
             "if-modified-since" "Sat, 05 Nov 1994 08:49:37 GMT")))
  (multiple-value-bind (root fs) (watched-tree (pattern-octets size))
    (let ((reply (request (app root :chunk-size 1000) "/blob.bin" :headers headers)))
      (ok (eql 416 (reply-status reply)))
      (ok (equal (format nil "bytes */~D" size) (header reply :content-range)))
      (ok (null (reads fs))))))

;;; M4: the redirect's query

(deftest-parametrize a-query-that-is-no-uri-query-gives-no-redirect
    ((query)
     ((format nil "a~C~CSet-Cookie: x=1" #\Return #\Newline))
     ((format nil "a~Cb" #\Newline))
     ((format nil "a~Cb" #\Tab))
     ((format nil "a~Cb" (code-char 0)))
     ((format nil "a~Cb" (code-char 127)))
     ((format nil "a~Cb" (code-char 133)))
     ("a b")
     ((format nil "caf~C" (code-char 233)))
     ;; a digit to DIGIT-CHAR-P, not to a URI
     ((format nil "a=%1~C" (code-char #x0663)))
     ("%") ("a=%4") ("a=%zz") ("a=%4g")
     ("a#b") ("a\"b") ("<a>") ("a\\b") ("a^b") ("a`b") ("a|b") ("{a}") ("a[0]=1"))
  (let* ((static (app (shared-root :memory)))
         (reply (request static (concatenate 'string "/assets?" query)))
         (legal "aZ09-._~!$&'()*+,;=:@/?%2F%c3%A9"))
    (ok (eql 404 (reply-status reply)))
    (ok (null (header reply :location)))
    (ok (null (reply-refusals reply)))
    ;; the file itself does not depend on the query, and a legal one is kept
    (ok (eql 200 (reply-status (request static (concatenate 'string "/assets/?" query)))))
    (ok (equal (concatenate 'string "/assets/?" legal)
               (header (request static (concatenate 'string "/assets?" legal)) :location)))))

;;; M5: a relative root

(deftest-parametrize a-relative-root-is-made-absolute-once
    ((root)
     ("www") ("www/") (#p"www/") ("./www/"))
  (with-local-tree (tree)
    (let ((base (pl:path-pathname (pl:parent tree)))
          (here (uiop:getcwd))
          (relative nil)
          (static nil))
      (unwind-protect
           (progn (uiop:chdir (uiop:ensure-directory-pathname base))
             (setf relative (handler :static-root root)
                   static (app root)))
        (uiop:chdir here))
      (ok (pl:absolute-p (static:static-files-handler-root relative)))
      (ok (eql 200 (reply-status (request static "/hello.txt"))))
      (ok (eql 404 (reply-status (request static "/../secret.txt")))))))

;;; L3: the option checks

(defun circular (&rest items)
  (let ((list (copy-list items)))
    (setf (cdr (last list)) list)))

(deftest-parametrize a-circular-index-list-is-an-option-error
    ((items)
     ('("index.html"))
     ('("index.html" "index.htm")))
  ;; no assertion names the list: a failed one prints its values
  (let* ((value (apply #'circular items))
         (outcome (handler-case
                      (bt:with-timeout (3)
                        (let ((condition (option-error (lambda ()
                                                         (handler :static-index value)))))
                          (and condition
                               (eq value (type-error-datum condition))
                               (stringp (princ-to-string condition))
                               (static:static-option-error-option condition))))
                    (bt:timeout () :hang))))
    (ok (eq :static-index outcome))))

(deftest-parametrize the-cache-control-function-s-value-is-checked
    ((value)
     (42)
     (:no-cache)
     ('("no-cache"))
     (#'identity)
     ((format nil "no-cache~C~Cx-injected: 1" #\Return #\Newline))
     ((format nil "a~Cb" #\Tab))
     ((format nil "a~Cb" (code-char 233))))
  (let ((static (app (shared-root :memory) :cache-control (constantly value))))
    (dolist (headers '(() ("if-none-match" "*")))
      (let ((condition (option-error (lambda () (request static "/hello.txt" :headers headers)))))
        (ok (typep condition 'static:static-option-error))
        (ok (eq :static-cache-control
                (and condition (static:static-option-error-option condition))))
        (ok (and condition (eq value (type-error-datum condition))))
        (ok (and condition (not (typep value (type-error-expected-type condition)))))))))

(deftest-parametrize use-value-for-the-cache-control-of-one-request
    ((given expected)
     ('("max-age=60") "max-age=60")
     ('(nil) nil)
     ;; the value given is checked in turn
     ('(7 "max-age=60") "max-age=60"))
  (let* ((signalled 0)
         (static (app (shared-root :memory) :cache-control (constantly 42)))
         (left given)
         (reply nil))
    (handler-bind ((static:static-option-error
                     (lambda (condition)
                       (incf signalled)
                       (let ((restart (find-restart 'use-value condition)))
                         (when (and restart left) (invoke-restart restart (pop left)))))))
      (setf reply (request static "/hello.txt"))
      (ok (eql (length given) signalled))
      (ok (eql 200 (reply-status reply)))
      (ok (equal expected (header reply :cache-control)))
      ;; for that request only
      (setf left given
            signalled 0)
      (request static "/hello.txt")
      (ok (eql (length given) signalled)))))

(deftest-parametrize header-strings-are-visible-ascii
    ((code)
     (1) (9) (11) (12) (27) (127) (128) (133) (160) (233) (#x2028))
  (let* ((value (format nil "no-~Ccache" (code-char code)))
         (condition (option-error (lambda () (handler :static-cache-control value)))))
    (ok (typep condition 'static:static-option-error))
    (ok (and condition (not (typep value (type-error-expected-type condition)))))))

(deftest-parametrize reinitialize-instance-checks-the-options
    ((initarg bad good reader expected)
     (:static-prefix "bad//prefix" "/good/" 'static:static-files-handler-prefix "/good")
     (:static-etag :bogus :stat 'static:static-files-handler-etag :stat)
     (:static-index ".." "home.html" 'static:static-files-handler-index '("home.html"))
     (:static-chunk-size 0 10 'static:static-files-handler-chunk-size 10)
     (:static-cache-control 5 nil 'static:static-files-handler-cache-control nil))
  (let* ((handler (handler))
         (before (funcall reader handler))
         (condition (option-error (lambda () (reinitialize-instance handler initarg bad)))))
    (ok (eq initarg (and condition (static:static-option-error-option condition))))
    ;; a refused option leaves the handler as it was
    (ok (equal before (funcall reader handler)))
    (handler-bind ((static:static-option-error
                     (lambda (condition) (store-value good condition))))
      (reinitialize-instance handler initarg bad))
    (ok (equal expected (funcall reader handler)))
    (reinitialize-instance (setf handler (handler)) initarg good)
    (ok (equal expected (funcall reader handler)))
    (ok (pl:path-p (static:static-files-handler-root handler)))))

(deftest-parametrize a-root-of-an-unknown-scheme-is-an-option-error
    ((root)
     ("nosuchscheme://x/y") ("http://www.example/"))
  (let ((condition (handler-case (option-error (lambda () (handler :static-root root)))
                     (pl:path-error () nil))))
    (ok (eq :static-root (and condition (static:static-option-error-option condition))))
    (ok (and condition (equal root (type-error-datum condition))))
    (ok (and condition (not (typep root (type-error-expected-type condition)))))
    (let* ((good (shared-root :memory))
           (handler (handler-case
                        (handler-bind ((static:static-option-error
                                         (lambda (condition) (store-value good condition))))
                          (handler :static-root root))
                      (pl:path-error () nil))))
      (ok (and handler (eq good (static:static-files-handler-root handler)))))))

(deftest-parametrize the-type-expected-of-an-index-is-accurate
    ((value)
     ("..") ("") ("a/b.html") ('("..")) ('("index.html" 5)) ('("index.html" . "x")))
  (let ((expected (type-error-expected-type
                   (option-error (lambda () (handler :static-index value))))))
    (ok (not (typep value expected)))
    (ok (every (lambda (good) (typep good expected))
               '("index.html" ("a.html" "b.html") nil)))))
