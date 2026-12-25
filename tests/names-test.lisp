;;;; What cl-stack-pathlib 0.27.0 refuses by itself, and the name on disk it
;;;; answers with (middleware-static#2): the reason a refused request signals,
;;;; and that no directory is listed where the answer has the name on disk.

(in-package #:middleware-static/tests)

(defun own-names-p ()
  "True where pathlib answers for the local filesystem with the names on disk."
  (and (windows-p) (string= "SBCL" (lisp-implementation-type))))

;;; Every PATH-ESCAPE-REASON has one refusal reason, whichever call met it.

(defclass refusing-filesystem (pl:memory-filesystem)
  ((call :initform nil :accessor refusing-call)
   (reason :initform nil :accessor refusing-reason))
  (:documentation "A memory filesystem whose CALL (:STAT or :OPEN) refuses
hello.txt for REASON."))

(defun refuse (fs call root relative)
  (when (and (eq call (refusing-call fs)) (search "hello.txt" (format nil "~A" relative)))
    (error 'pl:path-escape :path relative :root root :reason (refusing-reason fs))))

(defmethod pl:fs-stat-beneath :before ((fs refusing-filesystem) root relative)
  (refuse fs :stat root relative))

(defmethod pl:fs-open-beneath :before ((fs refusing-filesystem) root relative)
  (refuse fs :open root relative))

(deftest-parametrize the-reason-of-a-path-escape
    ((escape reason)
     ;; about the name: it is no entry's own name
     (:alias :alias)
     (:device :alias)
     (:character :alias)
     (:trailing :alias)
     (:colon :alias)
     (:separator :alias)
     (:nul :alias)
     ;; about the place: it is not beneath the root
     (:link :escape)
     (:parent :escape)
     (:absolute :escape)
     (:outside :escape)
     ;; what a later pathlib may add
     (:not-a-reason-yet :escape)
     (nil :escape))
  (dolist (call '(:stat :open))
    (let* ((root (make-memory-tree))
           (fs (change-class (pl:path-filesystem root) 'refusing-filesystem))
           (app (app root)))
      (testing (format nil "~S from ~(~A~)" escape call)
        (ok (eql 200 (reply-status (request app "/hello.txt"))))
        (setf (refusing-reason fs) escape
              (refusing-call fs) call)
        (let ((reply (request app "/hello.txt")))
          (ok (eql 404 (reply-status reply)))
          (ok (equal (list reason) (reply-refusals reply))))))))

;;; Characters Windows allows in no name, * and ? being its wildcards.

(deftest-parametrize characters-of-no-windows-name
    ((path)
     ("/hello.*") ("/hello.tx%3F") ("/hello.tx%3E") ("/hello%3C") ("/hello%22txt")
     ("/a%7Cb.txt") ("/*") ("/assets/*.js") ("/%3F%3F%3F/app.js"))
  (dolist (kind *kinds*)
    (check-path kind path 404 (if (and (eq kind :local) (windows-p)) :alias nil))))

;;; The names on disk

(defclass listed-filesystem (pl:local-filesystem)
  ((listings :initform '() :accessor listings))
  (:documentation "A local filesystem that records the directories listed."))

(defmethod pl:fs-iterdir-beneath :before ((fs listed-filesystem) root relative)
  (declare (ignore root))
  (push relative (listings fs)))

(defun listed-root (root)
  "ROOT, a local directory, on a LISTED-FILESYSTEM."
  (pl:make-path (pl:path-pathname root) :filesystem (make-instance 'listed-filesystem)))

(deftest-parametrize no-directory-is-listed-for-the-names-on-disk
    ((path status reason)
     ("/hello.txt" 200 nil)
     ("/assets/fonts/Inter.woff2" 200 nil)
     ("/" 200 nil)
     ("/nope.txt" 404 nil)
     ("/HELLO.TXT" 404 :alias)
     ("/ASSETS/app.js" 404 :alias)
     ("/assets/APP.JS" 404 :alias)
     ("/ASSETS" 404 :alias)
     ("/ASSETS/" 404 :alias))
  (if (own-names-p)
      (with-local-tree (root)
        (let* ((root (listed-root root))
               (reply (request (app root) path)))
          (ok (eql status (reply-status reply)))
          (ok (equal (and reason (list reason)) (reply-refusals reply)))
          (ok (null (listings (pl:path-filesystem root))))))
      (skip "pathlib does not answer with the names on disk here")))

(deftest an-index-file-under-another-case-is-not-served
  (let ((reply (request (app (shared-root :local) :index '("INDEX.HTML")) "/")))
    (ok (eql 404 (reply-status reply)))
    (ok (null (reply-refusals reply)))))

;;; A link beneath the root, where links are followed: the resolved path is the
;;; target's, and the link's own name is an entry all the same.

(deftest a-link-inside-the-root-is-served-under-its-own-name
  (let ((root (make-memory-tree)))
    (pl:create-symlink (child root "link.txt") "hello.txt")
    (let ((reply (request (app root) "/link.txt")))
      (ok (eql 200 (reply-status reply)))
      (ok (equalp (file-content "hello.txt") (utf8 (body-string reply))))
      (ok (null (reply-refusals reply))))
    (ok (eql 404 (reply-status (request (app root) "/LINK.TXT"))))))
