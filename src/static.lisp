;;;; middleware-static 0.2.1: a URL prefix served from a cl-stack-pathlib
;;;; directory, as a middleware-protocol mixin and as a plain Clack app
;;;; (middleware-protocol#6). Brief: cl-stack docs/capabilities/middleware.md,
;;;; "Static files". This header is the specification.
;;;;
;;;; STATIC-FILES-HANDLER (a mixin, subclass of HANDLER)
;;;;   Initargs (reader STATIC-FILES-HANDLER-<name>), defaults:
;;;;   :STATIC-ROOT — required. The directory served: a cl-stack-pathlib PATH
;;;;     (any filesystem: local, memory, zip), a pathname, or a string given
;;;;     to CL-STACK-PATHLIB:ENSURE-PATH (a file name, or a URI of a
;;;;     registered scheme such as zip://; one that pathlib makes no path of is
;;;;     a value of the wrong type). The reader returns an absolute PATH: a
;;;;     relative root is taken against the working directory once, at
;;;;     MAKE-INSTANCE. Whether the directory exists is not checked there: a
;;;;     root that is missing serves nothing.
;;;;   :STATIC-PREFIX — "/". The URL prefix: a string that starts with "/",
;;;;     whose segments are non-empty and hold none of / \\ ? # % nor a control
;;;;     character, and are not "." or "..". One trailing "/" is dropped
;;;;     ("/static/" is "/static"); the reader returns the normal form.
;;;;   :STATIC-INDEX — ("index.html"). The index file names tried, in order,
;;;;     for a directory: a name, a list of names, or NIL (directories serve
;;;;     nothing). A name is a non-empty string that is a valid segment (rule 3
;;;;     below). The reader returns a list.
;;;;   :STATIC-HIDDEN — NIL. True: names that start with "." may be served.
;;;;   :STATIC-POLICY — NIL. An extra policy-protocol layer (a POLICY, a
;;;;     LAYERED-POLICY or a symbol naming one), inner to the options' own
;;;;     layer: it can only tighten.
;;;;   :STATIC-CACHE-CONTROL — "no-cache". The Cache-Control value: a string
;;;;     (visible ASCII characters and spaces only), NIL (no header), or a
;;;;     function of the served file's NAME (root-relative, "/" separators, e.g.
;;;;     "assets/app.js") that returns such a string or NIL. What it returns is
;;;;     checked on each use: anything else signals STATIC-OPTION-ERROR with the
;;;;     restart USE-VALUE (for this request; checked again). A per-path rule is
;;;;     the caller's function, not a table here.
;;;;   :STATIC-ETAG — :CONTENT. :CONTENT: a strong ETag, the lowercase hex
;;;;     SHA-256 of the file's octets in double quotes (pathlib's content
;;;;     hash; canvas-protocol's asset ETag). :STAT: a weak one,
;;;;     W/"<mtime>-<size>", both lowercase hex, mtime in Unix seconds (no
;;;;     read of the file). NIL: no ETag.
;;;;   :STATIC-CHUNK-SIZE — 65536. A positive integer: the largest octet
;;;;     vector a response body holds (see BODY).
;;;;   A value of the wrong type (a circular or dotted list too) signals
;;;;   STATIC-OPTION-ERROR at MAKE-INSTANCE, with the restart STORE-VALUE (the
;;;;   new value is checked again). REINITIALIZE-INSTANCE checks the options it is
;;;;   given in the same way; one that is refused leaves the handler as it was.
;;;;
;;;; (STATIC-FILES-APP root &key app prefix index hidden policy cache-control
;;;;   etag chunk-size) → a Clack app: the mixin in front of APP (a Clack app)
;;;;   or, with no APP, of a terminal that answers 405 with Allow: GET, HEAD to
;;;;   a method other than GET / HEAD and 404 to everything else. The keys are
;;;;   the :STATIC-<name> initargs, same defaults and checks.
;;;;
;;;; PER REQUEST. HANDLE :AROUND on (STATIC-FILES-HANDLER CLACK-REQUEST) returns
;;;; (STATIC-FILES-ANSWER handler request) when that is not NIL, else
;;;; (CALL-NEXT-METHOD): whatever the mixin does not serve goes to the inner
;;;; layers unchanged. Requests of other classes pass through.
;;;; STATIC-FILES-ANSWER reads ENV = (CLACK-REQUEST-ENV request):
;;;;
;;;; 1. The method. ENV :REQUEST-METHOD other than :GET or :HEAD → NIL.
;;;;
;;;; 2. The path is ENV :REQUEST-URI up to the first "?" — the raw request
;;;;    target, never :PATH-INFO (a backend may have decoded that, each in its
;;;;    own way). It is split at "/" only, then each segment is
;;;;    percent-decoded once (ENCODING-PROTOCOL:PERCENT-DECODE, strict UTF-8,
;;;;    "+" is itself) — http-server-protocol's router does the same. A path
;;;;    that does not start with "/" ("*", an absolute-form URL) → NIL.
;;;;    The prefix: the path is under it when its first segments, decoded,
;;;;    are the prefix's segments ("/static" has "/static" and "/static/a"
;;;;    under it, not "/staticfoo"). Not under the prefix, or a prefix segment
;;;;    that does not decode → NIL, and nothing is signalled. The segments
;;;;    after the prefix are the REST.
;;;;
;;;; 3. Syntax, before the policy and before any filesystem call. The REST is
;;;;    refused when a segment
;;;;    - does not decode (a malformed escape, invalid UTF-8, a raw non-ASCII
;;;;      character), or holds a control character (code below 32, or 127):
;;;;      reason :MALFORMED;
;;;;    - is empty and not the last one ("//"), is "." or "..", holds "/",
;;;;      "\\" or ":" once decoded (%2F, %5C, a drive or stream name), or ends
;;;;      with "." or a space (names Windows opens as another file): reason
;;;;      :TRAVERSAL.
;;;;    These hold on every filesystem and every OS: a tree serves the same
;;;;    names everywhere. Nothing is normalised into a servable name, and a
;;;;    segment is never decoded twice ("%252e%252e" is the name "%2e%2e").
;;;;    The NAME of the request is the REST joined with "/": "assets/app.js";
;;;;    "" for the root; a last empty segment (a trailing "/") stays, as in
;;;;    "assets/": the directory form.
;;;;
;;;; 4. The policy: (STATIC-FILES-POLICY handler request) evaluated for the
;;;;    request (:action "serve" :resource NAME :context FACTS), FACTS being
;;;;    ((hidden)) when some segment starts with ".", else (). The policy is a
;;;;    layered policy: outside, the options' layer — default (permit :id
;;;;    "served") and, unless :STATIC-HIDDEN, (forbid :id "hidden" :when
;;;;    (hidden)) — then :STATIC-POLICY when given. Anything but a :PERMIT
;;;;    refuses: reason :POLICY. For a directory the policy is evaluated
;;;;    again for each index file tried (NAME + index name).
;;;;
;;;; 5. The filesystem, only through pathlib's operations beneath the root
;;;;    (STAT-BENEATH, ITERDIR-BENEATH, OPEN-BENEATH or READ-RANGE on what they
;;;;    resolved), so no ".." and no link leaves the root:
;;;;    - PATH-ESCAPE (a link out of the root; on Windows any link or
;;;;    - every segment must be the directory entry's own name, character for
;;;;      character. A name the filesystem reaches under another spelling
;;;;      (another case, an 8.3 short name), and on Windows one that is no
;;;;      entry's name at all (a device name, one of * ? " < > |): reason
;;;;      :ALIAS. The same name on a filesystem that gives it no meaning is just
;;;;      a missing one;
;;;;    - PATH-ESCAPE: its PATH-ESCAPE-REASON decides. About the name (:ALIAS
;;;;      :DEVICE :CHARACTER :TRAILING :COLON :SEPARATOR :NUL): reason :ALIAS.
;;;;      About the place (:LINK :PARENT :ABSOLUTE :OUTSIDE: a link out of the
;;;;      root, on Windows any link or junction), or any other: reason :ESCAPE;
;;;;    - missing, or neither a file nor a directory: not served, nothing
;;;;      signalled;
;;;;    - any other PATH-ERROR (permissions, I/O) propagates: it is not a 404;
;;;;    - a file whose name, once links are followed, is another one: the policy
;;;;      of rule 4 is asked about that name too, and must permit it. Refused:
;;;;      reason :POLICY, and the condition's STATIC-DECISION is about that
;;;;      name; an index file is passed over (rule 7).
;;;;    The layers: rule 3 stops what is hostile as text, rule 4 what the
;;;;    configuration hides, pathlib stops links, ".." and the names Windows
;;;;    takes for others, the entry-name check stops another case (it compares
;;;;    the names pathlib answers with where they are those on disk, on SBCL on
;;;;    Windows, and lists the directory elsewhere).
;;;; 6. A refused request (rules 3 to 5) signals STATIC-REQUEST-REFUSED (a
;;;;    plain CONDITION, by SIGNAL) and then is not served: the answer is NIL.
;;;;    A HANDLER-BIND around HANDLE can log it; unhandled, nothing happens.
;;;;    The response to a refused request is the one a missing file gets:
;;;;    nothing tells them apart.
;;;;
;;;; 7. What NAME reaches:
;;;;    - a file, no trailing "/" → the file (rule 8). With a trailing "/" →
;;;;      not served.
;;;;    - a directory, trailing "/" (or the root as "/") → the first index
;;;;      name that is permitted and is a file there; none → not served. Never
;;;;      a listing.
;;;;    - a directory, no trailing "/" → when it has such an index file: 308,
;;;;      :location the path (prefix included) with "/" appended, built from
;;;;      the decoded segments, each percent-encoded again, then "?" and the
;;;;      query when there is one; that header alone. The query is copied as it
;;;;      stands, so it must be a query of RFC 3986 3.4 (letters, digits,
;;;;      -._~!$&'()*+,;=:@/? and %XX); with any other character there is no
;;;;      redirect: not served, nothing signalled. :location starts with exactly
;;;;      one "/" (rule 3 leaves no "//" and no "\\"). Without an index
;;;;      file: not served. The root is a directory form under either
;;;;      spelling of prefix "/"; under "/static" the path "/static" is the
;;;;      form without the trailing "/".
;;;;    An index name the policy refuses is passed over; nothing is signalled
;;;;    for it. :STATIC-CACHE-CONTROL's function and STATIC-FILES-CONTENT-TYPE
;;;;    get the name of the file served (the index file's), and are not
;;;;    called when no file is served.
;;;;
;;;; 8. Serving the file F of N octets, modified at M (the stat's mtime):
;;;;    Headers of a 200, in this order, names as lowercase keywords, values
;;;;    strings but :content-length, an integer (the Hunchentoot backend
;;;;    refuses a string there):
;;;;      :content-type    (STATIC-FILES-CONTENT-TYPE handler name)
;;;;      :content-length  N
;;;;      :etag            per :STATIC-ETAG (absent for NIL)
;;;;      :last-modified   M as an IMF-fixdate (DATETIME-PROTOCOL:PRINT-HTTP-DATE)
;;;;      :accept-ranges   "bytes"
;;;;      :cache-control   per :STATIC-CACHE-CONTROL (absent for NIL)
;;;;      :x-content-type-options "nosniff"
;;;;    Preconditions (RFC 9110 13.2.2), in this order:
;;;;    a. If-None-Match present (an empty value is present too): "*", or a
;;;;       list holding the file's ETag by WEAK comparison (W/ ignored on both
;;;;       sides; tags compared as written, case-sensitive) → 304. With
;;;;       :STATIC-ETAG NIL only "*" matches. If-Modified-Since is then
;;;;       ignored, match or not.
;;;;    b. else If-Modified-Since, an IMF-fixdate not before M → 304. A value
;;;;       that does not parse is ignored.
;;;;    A 304 has :etag, :last-modified and :cache-control as the 200 would,
;;;;    no other header of the list above, and an empty body.
;;;;    If-Match and If-Unmodified-Since are not evaluated.
;;;;    Range (RFC 9110 14), GET only (HEAD ignores it), after the
;;;;    preconditions:
;;;;    c. If-Range present and not the file's validator → Range is ignored.
;;;;       An entity-tag matches by STRONG comparison (a weak tag never does,
;;;;       so never with :STATIC-ETAG :STAT or NIL); a date matches when it is
;;;;       exactly M's IMF-fixdate.
;;;;    d. "bytes=A-B", "bytes=A-", "bytes=-L" (decimal digits only, one
;;;;       range): B is clamped to N-1; -L is the last L
;;;;       octets, the whole file when L > N. A >= N, or L = 0, or N = 0 → 416
;;;;       with :content-range "bytes */N", :content-type "text/plain;
;;;;       charset=utf-8" and no octet of the file. Otherwise 206: the 200's
;;;;       headers with :content-length the range's length and :content-range
;;;;       "bytes A-B/N" after :content-length.
;;;;    e. Anything else in Range (another unit, several ranges, A > B, no
;;;;       digits) is ignored: the 200.
;;;;    HEAD: the GET's status and headers (:content-length N), an empty body;
;;;;    the file's octets are not read for the body.
;;;;    BODY. Always octets, never a pathname (not every filesystem has one)
;;;;    and never a list of vectors (the Hunchentoot backend takes only
;;;;    strings in a list). For LEN octets to send to a GET (200 / 206):
;;;;    LEN <= chunk size → one (UNSIGNED-BYTE 8) vector of LEN octets; else
;;;;    the Clack streaming response (a function of the responder) that
;;;;    writes the octets in order in vectors of chunk-size octets, the last
;;;;    one shorter when LEN is no multiple, read as it goes (never the whole
;;;;    file in memory), then closes the writer (:CLOSE T). HEAD, 304, 308
;;;;    and an empty file: the empty (UNSIGNED-BYTE 8) vector, not the empty
;;;;    list (with that the Hunchentoot backend sends Content-Length: 0 to a
;;;;    HEAD). 416 and the terminal's 404 / 405: a short text that repeats
;;;;    nothing of the request, :content-type "text/plain; charset=utf-8".
;;;;    The first octets are read before the head is given, so a file that
;;;;    vanished after its stat is "not served" (PATH-NOT-FOUND there is not
;;;;    an error). Once the head is out, a file that ends before
;;;;    :content-length octets are sent is an error of the streaming function,
;;;;    as any failure to read is: the server must close the connection, never
;;;;    answer another request on it.
;;;;    ONE VIEW. The validators and the body are of the same file:
;;;;    - a file of at most chunk-size octets is read once, whole, when its
;;;;      octets or its :CONTENT ETag are needed; that ETag is the hash of the
;;;;      octets read, and the body is taken from them. Another number of octets
;;;;      than the stat's: the file changed;
;;;;    - a larger file whose :CONTENT ETag is needed is hashed by a read of its
;;;;      own, then the first octets are read, then it is stat'ed again: another
;;;;      size or modification time (whole seconds): the file changed;
;;;;    - a file that changed is answered once more from a fresh stat; one that
;;;;      changes again is not served.
;;;;    The ETag is needed when it is sent (200, 206, 304) or compared (an
;;;;    entity-tag in If-None-Match or If-Range). So a 416 is decided from the
;;;;    stat alone, and reads nothing, unless the request holds such a tag.
;;;;
;;;; (STATIC-FILES-CONTENT-TYPE handler name) → the Content-Type of the file
;;;;   NAME. Default method: (MIME-PROTOCOL:GUESS-TYPE name) → type, encoding.
;;;;   Encoding NIL: the type, or "application/octet-stream" when unknown. An
;;;;   encoding ("app.js.gz"): the file is served as the compressed file it
;;;;   is, (MIME-PROTOCOL:LOOKUP-MIME name), and no Content-Encoding is ever
;;;;   sent. Then "; charset=utf-8" is appended to text/* and to
;;;;   application/json, application/xml, image/svg+xml (canvas-protocol's
;;;;   rule). No type table here: a missing type is mime-protocol's.
;;;; (STATIC-FILES-POLICY handler request) → the layered policy of rule 4.
;;;; (STATIC-FILES-DECISION handler request) → NIL when rules 1 and 2 give NIL,
;;;;   else a STATIC-DECISION for rules 3 and 4 (no filesystem call, nothing
;;;;   signalled): -NAME (NIL when rule 3 refused), -ALLOWED-P, -REFUSAL (NIL,
;;;;   :MALFORMED, :TRAVERSAL or :POLICY) and -POLICY-DECISION (the
;;;;   policy-protocol DECISION, NIL when rule 3 refused).
;;;; (EXPLAIN-STATIC-FILES handler request &optional stream) → the policy's
;;;;   explanation of that decision (POLICY-PROTOCOL:POLICY-EXPLAIN), or for a
;;;;   rule 3 refusal one line naming the reason; NIL when there is no
;;;;   decision. With STREAM, written there.
;;;;
;;;; Conditions:
;;;;   STATIC-OPTION-ERROR (a TYPE-ERROR): -OPTION is the initarg
;;;;     (:STATIC-PREFIX …), the datum the value given; the report names the
;;;;     option; restart STORE-VALUE at MAKE-INSTANCE, REINITIALIZE-INSTANCE and
;;;;     in STATIC-FILES-APP, USE-VALUE for what a :STATIC-CACHE-CONTROL
;;;;     function returned.
;;;;   STATIC-REQUEST-REFUSED (a CONDITION, not an ERROR): -REQUEST, -PATH (the
;;;;     raw path of rule 2), -REASON (:MALFORMED :TRAVERSAL :POLICY :ESCAPE
;;;;     :ALIAS), -DECISION (the STATIC-DECISION).
;;;;   policy-protocol, logic-protocol and pathlib conditions pass through
;;;;   unwrapped, except pathlib's PATH-ERROR for a :STATIC-ROOT string that it
;;;;   makes no path of: that is a STATIC-OPTION-ERROR (a TYPE-ERROR has no place
;;;;   for the cause).
;;;;
;;;; Not in 0.1.0: directory listings; a fallback file for unknown paths
;;;; (single-page apps: give :APP an app that answers them); precompressed
;;;; siblings and Content-Encoding; several ranges in one request; If-Match
;;;; and If-Unmodified-Since; a cache of hashes (each response that carries a
;;;; :CONTENT ETag hashes the file).

(in-package #:middleware-static)

;;; Conditions

(define-condition static-option-error (type-error)
  ((option :initarg :option :reader static-option-error-option
           :documentation "The initarg whose value is wrong, e.g. :STATIC-PREFIX."))
  (:documentation "A STATIC-FILES-HANDLER option of the wrong type (file header).")
  (:report (lambda (condition stream)
             (let ((*print-circle* t))    ; the value may be a circular list
               (format stream "The value ~S of ~S is not of type ~S."
                       (type-error-datum condition)
                       (static-option-error-option condition)
                       (type-error-expected-type condition))))))

(define-condition static-request-refused (condition)
  ((request :initarg :request :reader static-request-refused-request)
   (path :initarg :path :reader static-request-refused-path
         :documentation "The raw request path (ENV :REQUEST-URI up to \"?\").")
   (reason :initarg :reason :reader static-request-refused-reason
           :documentation ":MALFORMED, :TRAVERSAL, :POLICY, :ESCAPE or :ALIAS.")
   (decision :initarg :decision :initform nil :reader static-request-refused-decision
             :documentation "The STATIC-DECISION of the request."))
  (:documentation "Signalled (SIGNAL) for a request under the prefix that is refused; it is
then not served (file header, rule 6).")
  (:report (lambda (condition stream)
             (format stream "Static file request refused (~(~A~))."
                     (static-request-refused-reason condition)))))

;;; The decision of rules 3 and 4

(defclass static-decision ()
  ((name :initarg :name :initform nil :reader static-decision-name
         :documentation "The root-relative name asked for, or NIL when the syntax refused it.")
   (allowed-p :initarg :allowed-p :initform nil :reader static-decision-allowed-p)
   (refusal :initarg :refusal :initform nil :reader static-decision-refusal
            :documentation "NIL, :MALFORMED, :TRAVERSAL or :POLICY.")
   (policy-decision :initarg :policy-decision :initform nil
                    :reader static-decision-policy-decision
                    :documentation "The policy-protocol DECISION, or NIL."))
  (:documentation "What rules 3 and 4 of the file header say about one request."))

;;; The mixin

(defclass static-files-handler (handler)
  ((%static-root :initarg :static-root :reader static-files-handler-root)
   (%static-prefix :initarg :static-prefix :initform "/"
                   :reader static-files-handler-prefix)
   (%static-index :initarg :static-index :initform '("index.html")
                  :reader static-files-handler-index)
   (%static-hidden :initarg :static-hidden :initform nil
                   :reader static-files-handler-hidden)
   (%static-policy :initarg :static-policy :initform nil
                   :reader static-files-handler-policy)
   (%static-cache-control :initarg :static-cache-control :initform "no-cache"
                          :reader static-files-handler-cache-control)
   (%static-etag :initarg :static-etag :initform :content
                 :reader static-files-handler-etag)
   (%static-chunk-size :initarg :static-chunk-size :initform 65536
                       :reader static-files-handler-chunk-size))
  (:documentation "Static files mixin for Clack requests (file header)."))

(defmethod initialize-instance :after ((handler static-files-handler) &key)
  (loop for (option slot check) in *option-checks*
        for value = (and (slot-boundp handler slot) (slot-value handler slot))
        do (setf (slot-value handler slot) (checked-option option value check))))

(defmethod reinitialize-instance :around ((handler static-files-handler)
                                          &rest initargs)
  ;; around, so that a refused option leaves the handler as it was
  (apply #'call-next-method handler (checked-initargs initargs)))

(defun nothing-served (env)
  "The terminal of STATIC-FILES-APP without an APP."
  (if (member (getf env :request-method) '(:get :head))
      (text-response 404 "Not Found")
      (text-response 405 "Method Not Allowed" :allow "GET, HEAD")))

(defun static-files-app (root &key app (prefix "/") (index '("index.html")) hidden policy
                                (cache-control "no-cache") (etag :content)
                                (chunk-size 65536))
  "A Clack app serving the directory ROOT under PREFIX, in front of APP or of a
404 / 405 terminal (file header)."
  (clack-app (make-handler '(static-files-handler clack-handler)
                           :app (or app #'nothing-served)
                           :static-root root
                           :static-prefix prefix
                           :static-index index
                           :static-hidden hidden
                           :static-policy policy
                           :static-cache-control cache-control
                           :static-etag etag
                           :static-chunk-size chunk-size)))

;;; The protocol

(defgeneric static-files-answer (handler request)
  (:documentation "The response to REQUEST when HANDLER's static files serve it, else NIL
(file header, rules 1 to 8). A refused request signals STATIC-REQUEST-REFUSED
first."))

(defgeneric static-files-content-type (handler name)
  (:documentation "The Content-Type value of the file NAME (root-relative, / separators);
the default is mime-protocol's GUESS-TYPE (file header)."))

(defgeneric static-files-policy (handler request)
  (:documentation "The layered policy-protocol policy deciding whether a name may be served:
the options' layer, then :STATIC-POLICY (file header, rule 4)."))

(defun redirect-response (target segments)
  "The 308 to the directory form of the path TARGET, whose decoded REST is
SEGMENTS (rule 7). NIL when its query is not one that a URI can carry."
  (let ((query (target-query target)))
    (when (or (null query) (uri-query-p query))
      (list 308
            (list :location
                  (format nil "/~{~A/~}~@[?~A~]"
                          (mapcar #'encoding-protocol:percent-encode
                                  (append (target-prefix target) segments))
                          query))
            (empty-body)))))

(defun cache-control-value (handler name)
  "The Cache-Control value for the file NAME, or NIL."
  (let ((value (static-files-handler-cache-control handler)))
    (if (functionp value)
        (checked-cache-control (funcall value name))
        value)))

(defun view-response (handler env name stat)
  "Rule 8 for the file NAME as its FILE-STAT STAT shows it. → a response, NIL when
the file is gone since, :ESCAPE or :ALIAS when what has taken its place is
refused, or :CHANGED when it is no longer the file of STAT."
  (let* ((root (static-files-handler-root handler))
         (chunk-size (static-files-handler-chunk-size handler))
         (mode (static-files-handler-etag handler))
         (method (getf env :request-method))
         (size (cl-stack-pathlib:file-stat-size stat))
         (small-p (<= size chunk-size))
         (octets nil)                   ; all of a small file, once read
         (hashed-p nil))                ; a larger file was hashed by a read of its own
    (labels ((reading (function &rest arguments)
               (let ((result (handler-case (apply function arguments)
                               (cl-stack-pathlib:path-not-found () nil)
                               (cl-stack-pathlib:path-escape (condition) (escape-refusal condition)))))
                 (if (member result '(nil :escape :alias :changed))
                     (return-from view-response result)
                     result)))
             (whole ()
               (or octets (setf octets (reading #'whole-file root name size))))
             (hash ()
               (cond (small-p (cl-stack-pathlib:octets-hash (whole)))
                     (t (setf hashed-p t)
                        (reading #'cl-stack-pathlib:file-stat-hash stat))))
             (first-octets (start end)
               (cond ((= start end) (empty-body))
                     ((not small-p)
                      (reading #'octets-at root name start (min (- end start) chunk-size)))
                     ((= size (- end start)) (whole))
                     (t (subseq (whole) start end)))))
      (let ((file (make-representation
                   :size size :mtime (stat-mtime stat)
                   :etag (ecase mode
                           ((nil) nil)
                           (:stat (stat-etag stat))
                           (:content (lambda () (content-etag (hash))))))))
        (multiple-value-bind (status start end)
            (negotiate file method (getf env :headers))
          (cond ((= status 416)
                 (text-response 416 "Range Not Satisfiable"
                                :content-range (format nil "bytes */~D" size)))
                (t
                 (validator file)                 ; the hash, before the check below
                 (let* ((body-p (and (/= status 304) (not (eq method :head))))
                        (first (if body-p (first-octets start end) (empty-body))))
                   (when hashed-p (reading #'recheck root name stat))
                   (let ((headers (file-headers
                                   status file start end
                                   (and (/= status 304) (static-files-content-type handler name))
                                   (cache-control-value handler name))))
                     (if (and body-p (> (- end start) chunk-size))
                         (streamed-response status headers first root name start end)
                         (list status headers first)))))))))))

(defun file-response (handler env name stat)
  "VIEW-RESPONSE; for a file that changed under it, once more from a fresh stat. A
file that changes again is not served (NIL)."
  (let ((answer (view-response handler env name stat)))
    (when (eq answer :changed)
      (let ((stat (fresh-stat (static-files-handler-root handler) name)))
        (setf answer (if (typep stat 'cl-stack-pathlib:file-stat)
                         (view-response handler env name stat)
                         stat))))
    (if (eq answer :changed) nil answer)))

(defun answer-segments (handler request target segments)
  "Rules 5, 7 and 8 for the decoded REST SEGMENTS, which the policy permits. → a
response, NIL (not served), :ESCAPE or :ALIAS (refused), or (values :POLICY name)
for a link to NAME, which the policy refuses."
  (multiple-value-bind (what name stat)
      (reach (static-files-handler-root handler) segments
             (static-files-handler-index handler)
             (lambda (name) (nth-value 1 (name-decision handler request name))))
    (ecase what
      (:file (file-response handler (clack-request-env request) name stat))
      (:redirect (redirect-response target segments))
      (:policy (values what name))
      ((:escape :alias) what)
      (:missing nil))))

(defmethod static-files-answer ((handler static-files-handler) (request clack-request))
  (let ((target (handler-target handler request)))
    (when target
      (multiple-value-bind (decision segments) (decide handler request target)
        (multiple-value-bind (answer refused-name)
            (if (static-decision-allowed-p decision)
                (answer-segments handler request target segments)
                (static-decision-refusal decision))
          (cond ((keywordp answer)      ; the reason of a refusal (rule 6)
                 (signal 'static-request-refused
                         :request request :path (target-raw-path target)
                         :reason answer
                         :decision (if refused-name
                                       (decide-name handler request refused-name)
                                       decision))
                 nil)
                (t answer)))))))

(defmethod static-files-content-type ((handler static-files-handler) name)
  (multiple-value-bind (type encoding) (mime-protocol:guess-type name)
    (let ((type (cond (encoding (mime-protocol:lookup-mime name))
                      (type)
                      (t "application/octet-stream"))))
      (if (or (eql 5 (mismatch "text/" type))
              (member type '("application/json" "application/xml" "image/svg+xml")
                      :test #'string=))
          (concatenate 'string type "; charset=utf-8")
          type))))

(defparameter *hidden-names-refused*
  (policy-protocol:make-policy :name "static-files options"
                               :default '(permit :id "served")
                               :rules '((forbid :id "hidden" :when (hidden))))
  "The options' layer of rule 4.")

(defparameter *hidden-names-served*
  (policy-protocol:make-policy :name "static-files options"
                               :default '(permit :id "served"))
  "The options' layer of rule 4 with :STATIC-HIDDEN.")

(defmethod static-files-policy ((handler static-files-handler) request)
  (declare (ignore request))
  (let ((options (if (static-files-handler-hidden handler)
                     *hidden-names-served*
                     *hidden-names-refused*))
        (inner (static-files-handler-policy handler)))
    (if inner
        (policy-protocol:make-layered-policy options inner)
        (policy-protocol:make-layered-policy options))))

(defun handler-target (handler request)
  "The TARGET of REQUEST under HANDLER's prefix, or NIL (rules 1 and 2)."
  (request-target (clack-request-env request)
                  (prefix-segments (static-files-handler-prefix handler))))

(defun name-decision (handler request name)
  "The policy's DECISION on serving NAME, and as second value whether it permits."
  (let ((decision (policy-protocol:evaluate-policy
                   (static-files-policy handler request)
                   (policy-protocol:make-policy-request
                    :action "serve" :resources (list name)
                    :context (if (hidden-name-p name) '((hidden)) '())))))
    (values decision (eq :permit (policy-protocol:decision-effect decision)))))

(defun decide-name (handler request name)
  "Rule 4 on NAME. → a STATIC-DECISION."
  (multiple-value-bind (decision permitted-p) (name-decision handler request name)
    (make-instance 'static-decision
                   :name name :allowed-p permitted-p
                   :refusal (if permitted-p nil :policy)
                   :policy-decision decision)))

(defun decide (handler request target)
  "Rules 3 and 4 on TARGET. → (values STATIC-DECISION decoded-rest)."
  (multiple-value-bind (segments fault) (decode-rest (target-rest target))
    (if fault
        (make-instance 'static-decision :refusal fault)
        (values (decide-name handler request (join-segments segments)) segments))))

(defun static-files-decision (handler request)
  "→ a STATIC-DECISION for REQUEST, or NIL when it is not a GET / HEAD under the
prefix. No filesystem call (file header)."
  (let ((target (handler-target handler request)))
    (and target (values (decide handler request target)))))

(defun explain-static-files (handler request &optional stream)
  "The explanation of (STATIC-FILES-DECISION handler request) as text, or NIL
(file header)."
  (let ((decision (static-files-decision handler request)))
    (when decision
      (if (static-decision-policy-decision decision)
          (policy-protocol:policy-explain (static-decision-policy-decision decision)
                                          stream)
          (format stream "Refused before the policy, by the path's syntax: ~(~A~).~%"
                  (static-decision-refusal decision))))))

(defmethod handle :around ((handler static-files-handler) (request clack-request))
  "The static answer, else the inner layers (file header)."
  (or (static-files-answer handler request) (call-next-method)))
