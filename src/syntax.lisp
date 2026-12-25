;;;; Rules 1 to 3 of static.lisp's header: from a Clack env to the root-relative
;;;; name asked for. Text only: no filesystem call, no signal, and nothing is
;;;; repaired — a segment passes through as decoded or refuses the request.

(in-package #:middleware-static)

(defun split-segments (string)
  "The parts of STRING between its \"/\"s, empty ones included."
  (loop for start = 0 then (1+ end)
        for end = (position #\/ string :start start)
        collect (subseq string start end)
        while end))

(defun join-segments (segments)
  (format nil "~{~A~^/~}" segments))

(defun control-char-p (char)
  (or (< (char-code char) 32) (= (char-code char) 127)))

(defun header-text-p (object)
  "True when OBJECT is a string of visible ASCII characters and spaces."
  (and (stringp object)
       (every (lambda (char) (<= 32 (char-code char) 126)) object)))

(defun decode-segment (raw)
  "RAW percent-decoded once, or NIL when it does not decode."
  (handler-case (encoding-protocol:percent-decode raw)
    (encoding-protocol:encoding-decode-error () nil)))

(defun segment-fault (segment)
  "Why rule 3 refuses the decoded SEGMENT (NIL: it did not decode), or NIL.
The empty segment is the caller's: it depends on the place."
  (cond ((or (null segment) (some #'control-char-p segment)) :malformed)
        ((or (member segment '("." "..") :test #'string=)
             (find-if (lambda (char) (find char "/\\:")) segment)
             (and (plusp (length segment))
                  (find (char segment (1- (length segment))) ". ")))
         :traversal)))

(defun valid-segment-p (object)
  "True when OBJECT is a non-empty string that rule 3 lets through."
  (and (stringp object) (plusp (length object)) (null (segment-fault object))))

(defstruct target
  "The request target of a GET / HEAD under the prefix (rules 1 and 2)."
  raw-path                              ; :REQUEST-URI up to the first "?"
  query                                 ; what follows that "?", or NIL
  prefix                                ; the prefix's segments
  rest)                                 ; the segments after it, not yet decoded

(defun request-target (env prefix)
  "The TARGET of the Clack ENV under the segments PREFIX, or NIL."
  (let* ((uri (getf env :request-uri))
         (mark (position #\? uri))
         (path (subseq uri 0 mark)))
    (when (and (member (getf env :request-method) '(:get :head))
               (plusp (length path))
               (char= #\/ (char path 0)))
      (let ((segments (split-segments (subseq path 1))))
        (when (loop for wanted in prefix
                    for tail = segments then (rest tail)
                    for decoded = (and tail (decode-segment (first tail)))
                    always (and decoded (string= wanted decoded)))
          (make-target :raw-path path
                       :query (and mark (subseq uri (1+ mark)))
                       :prefix prefix
                       :rest (nthcdr (length prefix) segments)))))))

(defun decode-rest (raw-segments)
  "Rule 3 on the REST of a target. → (values segments NIL), or (values NIL
reason) for the first segment that is refused."
  (loop for (raw . more) on raw-segments
        for segment = (decode-segment raw)
        for fault = (or (segment-fault segment)
                        (and more (string= segment "") :traversal))
        when fault return (values nil fault)
        collect segment))

(defun directory-form-p (segments)
  "True when SEGMENTS end with the empty one: the path had a trailing \"/\"."
  (equal "" (first (last segments))))

(defun hidden-name-p (name)
  "True when some segment of NAME starts with \".\"."
  (some (lambda (segment)
          (and (plusp (length segment)) (char= #\. (char segment 0))))
        (split-segments name)))

(defun uri-query-p (string)
  "True when STRING is a query of RFC 3986 3.4 as it stands: pchar, \"/\" and \"?\"."
  (flet ((hex-digit-p (index)
           (and (< index (length string))
                (find (char string index) "0123456789ABCDEFabcdef"))))
    (loop for char across string
          for index from 0
          always (cond ((char= char #\%)
                        (and (hex-digit-p (+ index 1)) (hex-digit-p (+ index 2))))
                       ((alphanumericp char) (< (char-code char) 128))
                       (t (find char "-._~!$&'()*+,;=:@/?"))))))
