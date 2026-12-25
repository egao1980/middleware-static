;;;; Rules 5 and 7 of static.lisp's header: what a name reaches beneath the
;;;; root. Called only with segments that rules 3 and 4 let through.
;;;;
;;;; Two conditions are handled here, PATH-NOT-FOUND and PATH-ESCAPE; every
;;;; other PATH-ERROR is the caller's.

(in-package #:middleware-static)

(defun entry-name-p (root directory name)
  "True when the directory DIRECTORY beneath ROOT has an entry called NAME,
character for character."
  (member name (cl-stack-pathlib:iterdir-beneath root directory)
          :key #'car :test #'string=))

(defun probe (root parents name)
  "What the entry NAME of the directory PARENTS (segments, already accepted)
is: :FILE with its FILE-STAT as second value, :DIRECTORY, :MISSING (also what
is neither), :ESCAPE or :ALIAS."
  (handler-case
      (let* ((directory (join-segments parents))
             (stat (cl-stack-pathlib:stat-beneath
                    root (join-segments (append parents (list name)))))
             (kind (cl-stack-pathlib:file-stat-kind stat)))
        (cond ((not (entry-name-p root directory name)) :alias)
              ((eq kind :file) (values :file stat))
              ((eq kind :directory) :directory)
              (t :missing)))
    (cl-stack-pathlib:path-not-found () :missing)
    (cl-stack-pathlib:path-escape () :escape)))

(defun root-kind (root)
  ":DIRECTORY when ROOT is one, else :MISSING."
  (handler-case
      (if (eq :directory (cl-stack-pathlib:file-stat-kind
                          (cl-stack-pathlib:stat-beneath root "")))
          :directory
          :missing)
    (cl-stack-pathlib:path-not-found () :missing)))

(defun walk (root segments)
  "PROBE of each of SEGMENTS in turn, from the root down. The first that is not
a directory ends the walk: nothing is asked beneath a file."
  (let ((what (root-kind root)) (stat nil) (parents '()))
    (loop for (name . more) on segments
          while (eq what :directory)
          do (setf (values what stat) (probe root parents name)
                   parents (append parents (list name)))
             (when (and more (eq what :file))
               (setf what :missing)))
    (values what stat)))

(defun find-index (root directory index permitted-p)
  "The first name of INDEX that PERMITTED-P allows and that is a file in the
directory DIRECTORY (segments). → (values name stat), or NIL. A name passed
over is not a refusal of the request: nothing is signalled."
  (dolist (file index)
    (let ((name (join-segments (append directory (list file)))))
      (when (funcall permitted-p name)
        (multiple-value-bind (what stat) (probe root directory file)
          (when (eq what :file)
            (return (values name stat))))))))

(defun reach (root segments index permitted-p)
  "Rule 7 for the decoded REST SEGMENTS. → (values :FILE name stat), :REDIRECT,
:ESCAPE, :ALIAS or :MISSING (not served)."
  (let* ((directory-form-p (directory-form-p segments))
         (segments (if directory-form-p (butlast segments) segments)))
    (multiple-value-bind (what stat) (walk root segments)
      (case what
        (:file (if directory-form-p
                   :missing
                   (values :file (join-segments segments) stat)))
        (:directory
         (multiple-value-bind (name stat) (find-index root segments index permitted-p)
           (cond ((null name) :missing)
                 (directory-form-p (values :file name stat))
                 (t :redirect))))
        (t what)))))
