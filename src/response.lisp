;;;; Rule 8 of static.lisp's header: validators, preconditions, the range, the
;;;; headers and the body of a file that is served. FILE-ETAG and the last
;;;; section read files; the rest are functions of plain values.

(in-package #:middleware-static)

(defun text-response (status text &rest headers)
  "A response with a short TEXT that repeats nothing of the request."
  (list status
        (append headers (list :content-type "text/plain; charset=utf-8"))
        (list text)))

(defun empty-body ()
  (make-array 0 :element-type '(unsigned-byte 8)))

;;; Validators

(defconstant +unix-epoch+ 2208988800
  "1970-01-01T00:00:00Z as a universal time (pathlib's mtime is one).")

(defstruct representation
  "What the conditions of a request are held against. MTIME is in Unix seconds,
or NIL when the filesystem does not keep one: then there is no Last-Modified and
no :STAT ETag. ETAG is a string, NIL, or a function that gives the string: see
VALIDATOR."
  size mtime etag)

(defun stat-mtime (stat)
  (let ((mtime (cl-stack-pathlib:file-stat-mtime stat)))
    (and mtime (- mtime +unix-epoch+))))

(defun stat-etag (stat)
  "The weak ETag of :STATIC-ETAG :STAT, or NIL."
  (let ((mtime (stat-mtime stat)))
    (and mtime
         (format nil "W/\"~(~X-~X~)\"" mtime
                 (cl-stack-pathlib:file-stat-size stat)))))

(defun content-etag (hash)
  "The strong ETag of pathlib's content hash HASH (\"sha256:<hex>\")."
  (format nil "\"~A\"" (subseq hash (1+ (position #\: hash)))))

(defun validator (representation)
  "The ETag of REPRESENTATION, or NIL. One that takes a read of the file is
computed on the first call: only when it is compared or sent."
  (let ((etag (representation-etag representation)))
    (if (functionp etag)
        (setf (representation-etag representation) (funcall etag))
        etag)))

(defun last-modified (representation)
  (let ((mtime (representation-mtime representation)))
    (and mtime
         (datetime-protocol:print-http-date (datetime-protocol:make-instant mtime)))))

;;; Preconditions

(defun trim-ows (string)
  (string-trim '(#\Space #\Tab) string))

(defun entity-tags (string)
  "The entity-tags listed in STRING, quotes included and W/ dropped. The list
ends where the syntax does."
  (let ((tags '()) (position 0) (length (length string)))
    (labels ((at-p (char &optional (offset 0))
               (let ((place (+ position offset)))
                 (and (< place length) (char= char (char string place)))))
             (skip (characters)
               (loop while (and (< position length)
                                (find (char string position) characters))
                     do (incf position))))
      (loop
        (skip '(#\Space #\Tab #\,))
        (when (and (at-p #\W) (at-p #\/ 1))
          (incf position 2))
        (let ((end (and (at-p #\") (position #\" string :start (1+ position)))))
          (unless end (return))
          (push (subseq string position (1+ end)) tags)
          (setf position (1+ end)))
        (skip '(#\Space #\Tab))
        (unless (at-p #\,) (return))))
    (nreverse tags)))

(defun opaque-tag (etag)
  "ETAG without its W/."
  (subseq etag (position #\" etag)))

(defun if-none-match-p (value representation)
  "True when the If-None-Match VALUE holds the file's ETag, by weak comparison."
  (or (string= "*" (trim-ows value))
      (let* ((tags (entity-tags value))
             (etag (and tags (validator representation))))
        (and etag
             (member (opaque-tag etag) tags :test #'string=)
             t))))

(defun not-modified-since-p (value mtime)
  "True when VALUE is an IMF-fixdate not before MTIME."
  (let ((instant (handler-case (datetime-protocol:parse-http-date value)
                   (datetime-protocol:datetime-parse-error () nil))))
    (and instant mtime
         (>= (datetime-protocol:instant-seconds instant) mtime))))

(defun if-range-p (value representation)
  "True when the If-Range VALUE is the file's validator: its strong ETag or
exactly its Last-Modified."
  (let ((value (trim-ows value)))
    (if (and (plusp (length value)) (char= #\" (char value 0)))
        (equal value (validator representation)) ; a weak one starts with W
        (equal value (last-modified representation)))))

;;; Range

(defun decimal (string)
  "The integer STRING spells in ASCII digits only, or NIL."
  (and (plusp (length string))
       (every (lambda (char) (char<= #\0 char #\9)) string)
       (parse-integer string)))

(defun requested-range (value size)
  "The Range VALUE on a file of SIZE octets: (values start end), END exclusive;
:UNSATISFIABLE; or NIL when it is to be ignored."
  (let* ((value (trim-ows value))
         (unit "bytes=")
         (start (length unit))
         (dash (position #\- value)))
    (when (and dash (>= dash start) (string-equal unit value :end2 start))
      (let* ((before (subseq value start dash))
             (after (subseq value (1+ dash)))
             (first (decimal before))
             (last (decimal after)))
        (cond ((and (string= before "") last)
               (if (or (zerop last) (zerop size))
                   :unsatisfiable
                   (values (max 0 (- size last)) size)))
              ((not (and first
                         (or (string= after "") (and last (<= first last)))))
               nil)
              ((>= first size) :unsatisfiable)
              (t (values first (if last (min (1+ last) size) size))))))))

(defun negotiate (representation method headers)
  "What to answer to METHOD with the request HEADERS (a hash table of lowercase
names, or NIL). → (values status start end): the octets [START, END) for a 200
or 206."
  (flet ((header (name)
           (and headers (values (gethash name headers)))))
    (let ((size (representation-size representation))
          (if-none-match (header "if-none-match"))
          (if-modified-since (header "if-modified-since"))
          (if-range (header "if-range"))
          (range (header "range")))
      (cond ((if if-none-match
                 (if-none-match-p if-none-match representation)
                 (and if-modified-since
                      (not-modified-since-p if-modified-since
                                            (representation-mtime representation))))
             304)
            ((and range
                  (eq method :get)
                  (or (null if-range) (if-range-p if-range representation)))
             (multiple-value-bind (start end) (requested-range range size)
               (case start
                 ((nil) (values 200 0 size))
                 (:unsatisfiable 416)
                 (t (values 206 start end)))))
            (t (values 200 0 size))))))

;;; Headers

(defun file-headers (status representation start end content-type cache-control)
  "The headers of a 200, 206 or 304, in the order of the file header. A value
that is NIL has no header."
  (let ((body-p (/= status 304)))
    (loop for (name value)
            on (list :content-type (and body-p content-type)
                     :content-length (and body-p (- end start))
                     :content-range (and (= status 206)
                                         (format nil "bytes ~D-~D/~D" start (1- end)
                                                 (representation-size representation)))
                     :etag (validator representation)
                     :last-modified (last-modified representation)
                     :accept-ranges (and body-p "bytes")
                     :cache-control cache-control
                     :x-content-type-options (and body-p "nosniff"))
          by #'cddr
          when value collect name and collect value)))

;;; Reading

(defun read-octets (stream count)
  "The next COUNT octets of STREAM, fewer at its end."
  (let* ((octets (make-array count :element-type '(unsigned-byte 8)))
         (end (read-sequence octets stream)))
    (if (= end count) octets (subseq octets 0 end))))

(defun skip-octets (stream count)
  "Move STREAM, just opened, COUNT octets on: by FILE-POSITION where the stream
has one, else by reading."
  (unless (or (zerop count) (file-position stream count))
    (loop with buffer = (make-array (min count 65536) :element-type '(unsigned-byte 8))
          while (plusp count)
          do (let ((read (read-sequence buffer stream :end (min count (length buffer)))))
               (when (zerop read) (return))
               (decf count read)))))

(defun call-with-octets (function root name start)
  "Call FUNCTION with an octet stream on the file NAME beneath ROOT, at START.
The stream is closed on the way out."
  (with-open-stream (stream (cl-stack-pathlib:open-beneath root name))
    (skip-octets stream start)
    (funcall function stream)))

(defun octets-at (root name start count)
  "COUNT octets of the file NAME from START, or :CHANGED when it has become
shorter since its stat: then it is not the file the headers describe."
  (let ((octets (call-with-octets (lambda (stream) (read-octets stream count))
                                  root name start)))
    (if (= count (length octets)) octets :changed)))

(defun whole-file (root name size)
  "The octets of the file NAME, or :CHANGED when they are no longer SIZE octets
(one more is asked for, so a longer file shows)."
  (let ((octets (call-with-octets (lambda (stream) (read-octets stream (1+ size)))
                                  root name 0)))
    (if (= size (length octets)) octets :changed)))

(defun fresh-stat (root name)
  "The FILE-STAT of the file NAME as it is now, NIL when it is gone, or :ESCAPE
or :ALIAS when what has taken its place is refused."
  (handler-case
      (let ((stat (cl-stack-pathlib:stat-beneath root name)))
        (and (eq :file (cl-stack-pathlib:file-stat-kind stat)) stat))
    (cl-stack-pathlib:path-not-found () nil)
    (cl-stack-pathlib:path-escape (condition) (escape-refusal condition))))

(defun recheck (root name stat)
  "T while the file NAME has the size and the modification time of STAT, else
:CHANGED, or what FRESH-STAT gives for a file that is gone."
  (let ((now (fresh-stat root name)))
    (cond ((not (typep now 'cl-stack-pathlib:file-stat)) now)
          ((and (= (cl-stack-pathlib:file-stat-size stat)
                   (cl-stack-pathlib:file-stat-size now))
                (eql (cl-stack-pathlib:file-stat-mtime stat)
                     (cl-stack-pathlib:file-stat-mtime now)))
           t)
          (t :changed))))

(define-condition file-cut-short (error)
  ((missing :initarg :missing :reader file-cut-short-missing))
  (:documentation "A file became shorter while it was streamed. The head with its
Content-Length is out, so only a closed connection tells the client.")
  (:report (lambda (condition stream)
             (format stream "The file ended ~D octet~:P before the Content-Length sent for it."
                     (file-cut-short-missing condition)))))

(defun streamed-response (status headers first root name start end)
  "The Clack streaming response with the octets [START, END) of the file NAME, of
which FIRST is the first chunk, already read. The file is opened again when the
server asks for the body, so a response that is never sent holds no stream. The
writer is closed whatever happens; an error on the way still reaches the server,
and a file that ends before END is one (FILE-CUT-SHORT)."
  (lambda (responder)
    (let ((writer (funcall responder (list status headers)))
          (size (length first)))
      (unwind-protect
           (progn
             (funcall writer first)
             (call-with-octets
              (lambda (stream)
                (loop with left = (- end start size)
                      while (plusp left)
                      do (let ((octets (read-octets stream (min left size))))
                           (when (zerop (length octets))
                             (error 'file-cut-short :missing left))
                           (funcall writer octets)
                           (decf left (length octets)))))
              root name (+ start size)))
        (funcall writer nil :close t)))))
