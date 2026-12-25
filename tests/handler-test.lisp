;;;; The mixin in a handler, the Clack app form, options and conditions,
;;;; decisions and explanations.

(in-package #:middleware-static/tests)

;;; Options

(defun handler (&rest initargs)
  "A STATIC-FILES-HANDLER on the shared memory tree in front of a Clack app."
  (apply #'mw:make-handler '(static:static-files-handler clack:clack-handler)
         (append initargs
                 (unless (member :static-root initargs) (list :static-root (shared-root :memory)))
                 (unless (member :app initargs)
                   (list :app (lambda (env) (declare (ignore env)) '(418 () ("inner"))))))))

(deftest the-defaults
  (let ((h (handler)))
    (ok (typep h 'static:static-files-handler))
    (ok (typep h 'mw:handler))
    (ok (pl:path-p (static:static-files-handler-root h)))
    (ok (equal "/" (static:static-files-handler-prefix h)))
    (ok (equal '("index.html") (static:static-files-handler-index h)))
    (ok (null (static:static-files-handler-hidden h)))
    (ok (null (static:static-files-handler-policy h)))
    (ok (equal "no-cache" (static:static-files-handler-cache-control h)))
    (ok (eq :content (static:static-files-handler-etag h)))
    (ok (eql 65536 (static:static-files-handler-chunk-size h)))))

(deftest-parametrize options-are-normalised
    ((initarg value reader expected)
     (:static-prefix "/static/" 'static:static-files-handler-prefix "/static")
     (:static-prefix "/static" 'static:static-files-handler-prefix "/static")
     (:static-prefix "/a/b/" 'static:static-files-handler-prefix "/a/b")
     (:static-prefix "/" 'static:static-files-handler-prefix "/")
     (:static-index "home.html" 'static:static-files-handler-index '("home.html"))
     (:static-index '("a.html" "b.html") 'static:static-files-handler-index '("a.html" "b.html"))
     (:static-index nil 'static:static-files-handler-index nil)
     (:static-etag :stat 'static:static-files-handler-etag :stat)
     (:static-etag nil 'static:static-files-handler-etag nil)
     (:static-chunk-size 1 'static:static-files-handler-chunk-size 1)
     (:static-cache-control nil 'static:static-files-handler-cache-control nil)
     (:static-hidden t 'static:static-files-handler-hidden t))
  (ok (equal expected (funcall reader (handler initarg value)))))

(deftest the-root-reader-returns-a-path
  (ok (pl:path-p (static:static-files-handler-root (handler :static-root "/srv/www/"))))
  (ok (pl:path-p (static:static-files-handler-root (handler :static-root #p"/srv/www/"))))
  (let ((root (shared-root :memory)))
    (ok (eq root (static:static-files-handler-root (handler :static-root root))))))

(defun option-error (thunk)
  "The STATIC-OPTION-ERROR THUNK signals, or NIL."
  (handler-case (progn (setf *sink* (funcall thunk)) nil)
    (static:static-option-error (condition) condition)))

(deftest-parametrize bad-options
    ((initarg value)
     (:static-root 42)
     (:static-root nil)
     (:static-root :here)
     (:static-prefix "static")
     (:static-prefix "")
     (:static-prefix "/a//b")
     (:static-prefix "/a/../b")
     (:static-prefix "/a/./b")
     (:static-prefix "/a?b")
     (:static-prefix "/a#b")
     (:static-prefix "/a%20b")
     (:static-prefix "/a\\b")
     (:static-prefix 7)
     (:static-prefix nil)
     (:static-prefix :static)
     (:static-index 5)
     (:static-index '("a/b.html"))
     (:static-index '(".."))
     (:static-index '(""))
     (:static-index "")
     (:static-index '("index.html" 5))
     (:static-index '("index.html" . "x"))
     (:static-index "a\\b")
     (:static-index "a:b")
     (:static-index "index.html.")
     (:static-policy "a policy")
     (:static-policy 42)
     (:static-policy '(forbid :resource "*.map"))
     (:static-cache-control 5)
     (:static-cache-control :no-cache)
     (:static-cache-control (format nil "no-cache~C~Cx-injected: 1" #\Return #\Newline))
     (:static-cache-control (format nil "a~Cb" #\Newline))
     (:static-cache-control (format nil "a~Cb" (code-char 0)))
     (:static-etag :md5)
     (:static-etag t)
     (:static-etag "content")
     (:static-chunk-size 0)
     (:static-chunk-size -1)
     (:static-chunk-size 1.5)
     (:static-chunk-size nil)
     (:static-chunk-size "big"))
  (let ((condition (option-error (lambda () (handler initarg value)))))
    (ok (typep condition 'static:static-option-error))
    (ok (typep condition 'type-error))
    (ok (eq initarg (static:static-option-error-option condition)))
    (ok (equal value (type-error-datum condition)))
    ;; the report names the option
    (ok (search (string-downcase (symbol-name initarg))
                (string-downcase (princ-to-string condition))))))

(deftest a-missing-root-is-an-option-error
  (let ((condition (option-error
                    (lambda ()
                      (mw:make-handler '(static:static-files-handler clack:clack-handler)
                                       :app (constantly nil))))))
    (ok (typep condition 'static:static-option-error))
    (ok (eq :static-root (static:static-option-error-option condition)))))

(deftest the-app-form-checks-the-same-options
  (flet ((bad (&rest options)
           (let ((condition (option-error
                             (lambda () (apply #'app (shared-root :memory) options)))))
             (and condition (static:static-option-error-option condition)))))
    (ok (eq :static-prefix (bad :prefix "static")))
    (ok (eq :static-index (bad :index 5)))
    (ok (eq :static-policy (bad :policy 42)))
    (ok (eq :static-cache-control (bad :cache-control 5)))
    (ok (eq :static-etag (bad :etag :md5)))
    (ok (eq :static-chunk-size (bad :chunk-size 0))))
  (let ((condition (option-error (lambda () (app 42)))))
    (ok (and condition (eq :static-root (static:static-option-error-option condition))))))

(deftest-parametrize store-value-recovers-an-option
    ((initarg bad good reader expected)
     (:static-prefix "static" "/static/" 'static:static-files-handler-prefix "/static")
     (:static-etag :md5 :stat 'static:static-files-handler-etag :stat)
     (:static-chunk-size 0 4096 'static:static-files-handler-chunk-size 4096)
     (:static-index 5 "home.html" 'static:static-files-handler-index '("home.html"))
     (:static-cache-control 5 "max-age=60" 'static:static-files-handler-cache-control "max-age=60"))
  (let* ((signalled 0)
         (h (handler-bind ((static:static-option-error
                             (lambda (condition)
                               (incf signalled)
                               (let ((restart (find-restart 'store-value condition)))
                                 (when restart (invoke-restart restart good))))))
              (handler initarg bad))))
    (ok (eql 1 signalled))
    (ok (equal expected (funcall reader h)))))

(deftest a-stored-value-is-checked-again
  (let* ((values (list "still-bad" "/also bad?" "/good"))
         (seen '())
         (h (handler-bind ((static:static-option-error
                             (lambda (condition)
                               (push (type-error-datum condition) seen)
                               (invoke-restart (find-restart 'store-value condition)
                                               (pop values)))))
              (handler :static-prefix "bad"))))
    (ok (equal '("bad" "still-bad" "/also bad?") (reverse seen)))
    (ok (equal "/good" (static:static-files-handler-prefix h)))))

(deftest store-value-in-the-app-form
  (let* ((static (handler-bind ((static:static-option-error
                                  (lambda (condition)
                                    (invoke-restart (find-restart 'store-value condition)
                                                    "/files"))))
                   (app (shared-root :memory) :prefix "files")))
         (reply (request static "/files/hello.txt")))
    (ok (eql 200 (reply-status reply)))
    (ok (equalp (file-content "hello.txt") (reply-body reply)))))

(deftest the-condition-tree
  (ok (subtypep 'static:static-option-error 'type-error))
  (ok (subtypep 'static:static-request-refused 'condition))
  (ok (not (subtypep 'static:static-request-refused 'error)))
  (ok (not (subtypep 'static:static-request-refused 'warning)))
  (ok (not (subtypep 'static:static-request-refused 'serious-condition))))

;;; The mixin: what it serves, and what goes on to the inner layers

(defun recording-app (calls)
  "A Clack app that records each env in the cons CALLS and answers 418."
  (lambda (env)
    (push env (car calls))
    (list 418 '(:content-type "text/plain") (list "inner app"))))

(deftest-parametrize what-reaches-the-inner-app
    ((uri method inner-p)
     ;; served: the inner app does not run
     ("/hello.txt" :get nil)
     ("/hello.txt" :head nil)
     ("/" :get nil)
     ("/assets" :get nil)                           ; the redirect
     ("/alpha.txt" :get nil)
     ;; everything else is the inner app's
     ("/nope" :get t)
     ("/api/users" :get t)
     ("/hello.txt" :post t)
     ("/hello.txt" :put t)
     ("/hello.txt" :delete t)
     ("/hello.txt" :options t)
     ("/" :post t)
     ("/docs/" :get t)                              ; a directory with no index
     ("/docs" :get t)
     ("/.env" :get t)                               ; hidden
     ("/../secret.txt" :get t)                      ; refused
     ("/..%2fsecret.txt" :get t)
     ("/%00" :get t)
     ("//hello.txt" :get t)
     ("/hello.txt/" :get t)
     ("*" :options t))
  (let* ((calls (list '()))
         (static (clack:clack-app (handler :app (recording-app calls))))
         (the-env (env uri :method method))
         (reply (call-app static the-env)))
    (ok (not (leak-p reply)))
    (cond (inner-p
           (ok (eql 418 (reply-status reply)))
           (ok (eql 1 (length (car calls))))
           ;; the inner app sees the request as it came
           (ok (equal uri (getf (first (car calls)) :request-uri)))
           (ok (eq method (getf (first (car calls)) :request-method)))
           (ok (equal (getf the-env :path-info) (getf (first (car calls)) :path-info))))
          (t
           (ok (member (reply-status reply) '(200 308)))
           (ok (null (car calls)))))))

(deftest the-mixin-under-a-prefix
  (let* ((calls (list '()))
         (static (clack:clack-app (handler :app (recording-app calls) :static-prefix "/static"))))
    (ok (eql 200 (reply-status (request static "/static/hello.txt"))))
    (ok (null (car calls)))
    (dolist (uri '("/hello.txt" "/" "/staticfoo/hello.txt" "/static/nope" "/api"))
      (ok (eql 418 (reply-status (request static uri)))))
    (ok (eql 5 (length (car calls))))))

(deftest the-app-form-in-front-of-an-app
  (let* ((calls (list '()))
         (static (app (shared-root :memory) :app (recording-app calls) :prefix "/static")))
    (ok (eql 200 (reply-status (request static "/static/hello.txt"))))
    (ok (eql 418 (reply-status (request static "/static/nope"))))
    (ok (eql 418 (reply-status (request static "/other"))))
    (ok (eql 418 (reply-status (request static "/static/hello.txt" :method :post))))
    (ok (eql 3 (length (car calls))))))

(deftest the-app-form-alone
  (let ((static (app (shared-root :memory))))
    (ok (functionp static))
    (let ((reply (request static "/nope")))
      (ok (eql 404 (reply-status reply)))
      (ok (equal "text/plain; charset=utf-8" (header reply :content-type)))
      (ok (null (header reply :allow))))
    (let ((reply (request static "/nope" :method :head)))
      (ok (eql 404 (reply-status reply))))
    (let ((reply (request static "/nope" :method :post)))
      (ok (eql 405 (reply-status reply)))
      (ok (equal "GET, HEAD" (header reply :allow))))
    ;; a 404 never repeats what the request sent
    (let ((reply (request static "/no-such-name-0451")))
      (ok (not (search "0451" (body-string reply)))))))

(deftest requests-of-another-class-pass-through
  (let ((h (mw:make-handler '(static:static-files-handler mw:function-handler)
                            :function (lambda (request) (list :inner request))
                            :static-root (shared-root :memory)))
        (plain (make-instance 'mw:request)))
    (ok (equal (list :inner plain) (mw:handle h plain)))
    (ok (equal (list :inner "/hello.txt") (mw:handle h "/hello.txt")))))

(deftest static-files-answer-is-the-seam
  (let ((h (handler)))
    (testing "NIL for what the static files do not serve"
      (ok (null (static:static-files-answer h (clack-request "/nope"))))
      (ok (null (static:static-files-answer h (clack-request "/hello.txt" :method :post))))
      (ok (null (static:static-files-answer h (clack-request "/docs/")))))
    (testing "a Clack response for a file"
      (let ((reply (realise (static:static-files-answer h (clack-request "/hello.txt"))
                            (make-reply))))
        (ok (eql 200 (reply-status reply)))
        (ok (equalp (file-content "hello.txt") (reply-body reply)))))
    (testing "a refusal is signalled, then NIL"
      (let ((reasons '()))
        (ok (null (handler-bind ((static:static-request-refused
                                   (lambda (c)
                                     (push (static:static-request-refused-reason c) reasons))))
                    (static:static-files-answer h (clack-request "/../secret.txt")))))
        (ok (equal '(:traversal) reasons))))))

(defclass counting-handler (static:static-files-handler clack:clack-handler)
  ((answers :initform 0 :accessor answers)))

(defmethod static:static-files-answer :around ((handler counting-handler) request)
  (let ((answer (call-next-method)))
    (when answer (incf (answers handler)))
    answer))

(deftest a-subclass-wraps-the-answer
  (let* ((h (make-instance 'counting-handler :static-root (shared-root :memory)
                                             :app (constantly '(418 () ("inner")))))
         (static (clack:clack-app h)))
    (ok (eql 200 (reply-status (request static "/hello.txt"))))
    (ok (eql 418 (reply-status (request static "/nope"))))
    (ok (eql 200 (reply-status (request static "/"))))
    (ok (eql 2 (answers h)))))

;;; In a stack with error-handler and response-headers-handler

(defun stack (root &rest initargs)
  "The static files inside ERROR-HANDLER, so a filesystem error is mapped, and
inside RESPONSE-HEADERS-HANDLER, so every answer carries the header."
  (clack:clack-app
   (apply #'mw:make-handler
          '(headers:response-headers-handler mw:error-handler
            static:static-files-handler clack:clack-handler)
          :static-root root
          :response-headers '(:x-frame-options "DENY")
          :error-function (lambda (request condition)
                            (declare (ignore request))
                            (list 500 '(:content-type "text/plain")
                                  (list (format nil "mapped: ~A" (type-of condition)))))
          initargs)))

(deftest the-mixin-in-a-stack
  (let* ((root (make-memory-tree))
         (static (stack root
                        :app (lambda (env)
                               (if (equal (getf env :path-info) "/boom")
                                   (error "inner failure")
                                   '(200 (:content-type "text/plain") ("inner app"))))
                        :static-chunk-size 1000)))
    (write-file root "blob.bin" (pattern-octets 2500))
    (testing "a file gets the configured header after its own"
      (let ((reply (request static "/hello.txt")))
        (ok (eql 200 (reply-status reply)))
        (ok (equal "DENY" (header reply :x-frame-options)))
        (ok (equal "nosniff" (header reply :x-content-type-options)))
        (ok (equalp (file-content "hello.txt") (reply-body reply)))))
    (testing "so does a streamed file, at its head"
      (let ((reply (request static "/blob.bin")))
        (ok (eq :stream (reply-shape reply)))
        (ok (equal "DENY" (header reply :x-frame-options)))
        (ok (eql 2500 (header reply :content-length)))
        (ok (equalp (pattern-octets 2500) (reply-body reply)))))
    (testing "and a 304, a 206, a 308"
      (ok (equal "DENY" (header (request static "/hello.txt" :headers '("if-none-match" "*"))
                                :x-frame-options)))
      (ok (equal "DENY" (header (request static "/hello.txt" :headers '("range" "bytes=0-1"))
                                :x-frame-options)))
      (ok (equal "DENY" (header (request static "/assets") :x-frame-options))))
    (testing "the inner app answers the rest"
      (let ((reply (request static "/api")))
        (ok (eql 200 (reply-status reply)))
        (ok (equal "inner app" (body-string reply)))
        (ok (equal "DENY" (header reply :x-frame-options)))))
    (testing "an inner error is mapped"
      (let ((reply (request static "/boom")))
        (ok (eql 500 (reply-status reply)))
        (ok (equal "mapped: SIMPLE-ERROR" (body-string reply)))
        (ok (equal "DENY" (header reply :x-frame-options)))))))

;;; Filesystem errors that are not "no such file" are errors

(defclass failing-filesystem (pl:memory-filesystem)
  ((armed :initform nil :accessor armed))
  (:documentation "A memory filesystem where, once ARMED, the beneath operations on
\"locked.txt\" (stat, open) and reading it fail with a PATH-ERROR that is not
PATH-NOT-FOUND. Listing its directory still works."))

(defun locked-p (fs name)
  (and (armed fs) (search "locked.txt" (format nil "~A" name))))

(defun fail-locked (fs)
  (error 'pl:path-error :path "locked.txt" :filesystem fs :message "permission denied"))

(defmethod pl:fs-stat-beneath :around ((fs failing-filesystem) root relative)
  (if (locked-p fs relative) (fail-locked fs) (call-next-method)))

(defmethod pl:fs-open-beneath :around ((fs failing-filesystem) root relative)
  (if (locked-p fs relative) (fail-locked fs) (call-next-method)))

(defmethod pl:fs-read-range :around ((fs failing-filesystem) pathname start end)
  (declare (ignore start end))
  (if (locked-p fs pathname) (fail-locked fs) (call-next-method)))

(defmethod pl:fs-read-bytes :around ((fs failing-filesystem) pathname)
  (if (locked-p fs pathname) (fail-locked fs) (call-next-method)))

(defun make-failing-tree ()
  (let* ((fs (change-class (pl:make-memory-filesystem) 'failing-filesystem))
         (root (pl:path "/srv/www/" :filesystem fs :directory t)))
    (pl:mkdir root)
    (pl:write-bytes (pl:join root "hello.txt") (utf8 "hello"))
    (pl:write-bytes (pl:join root "locked.txt") (utf8 "locked"))
    (setf (armed fs) t)
    root))

(deftest a-filesystem-error-is-not-a-404
  (let ((root (make-failing-tree)))
    (testing "the tree works"
      (ok (eql 200 (reply-status (request (app root) "/hello.txt"))))
      (ok (eql 404 (reply-status (request (app root) "/nope.txt")))))
    (testing "the error reaches the caller as it is"
      (ok (signals (setf *sink* (request (app root) "/locked.txt")) 'pl:path-error))
      (ok (not (typep (handler-case (request (app root) "/locked.txt")
                        (pl:path-error (c) c))
                      'pl:path-not-found))))
    (testing "in a stack the error handler maps it"
      (let ((reply (request (stack root :app (constantly '(404 () ("inner")))) "/locked.txt")))
        (ok (eql 500 (reply-status reply)))
        (ok (equal "mapped: PATH-ERROR" (body-string reply)))
        (ok (equal "DENY" (header reply :x-frame-options)))))))

;;; Refusals are signalled, not errors

(deftest-parametrize a-refusal-is-signalled
    ((uri reason raw-path)
     ("/../secret.txt" :traversal "/../secret.txt")
     ("/..%2fsecret.txt?x=1" :traversal "/..%2fsecret.txt")
     ("/%00" :malformed "/%00")
     ("/.env" :policy "/.env")
     ("/.git/config?ref=main" :policy "/.git/config"))
  (let* ((static (app (shared-root :memory)))
         (reply (request static uri))
         (condition (first (reply-conditions reply))))
    (ok (eql 404 (reply-status reply)))
    (ok (eql 1 (length (reply-conditions reply))))
    (ok (typep condition 'static:static-request-refused))
    (ok (eq reason (static:static-request-refused-reason condition)))
    (ok (equal raw-path (static:static-request-refused-path condition)))
    (ok (typep (static:static-request-refused-request condition) 'clack:clack-request))
    (ok (equal uri (getf (clack:clack-request-env
                          (static:static-request-refused-request condition))
                         :request-uri)))
    (let ((decision (static:static-request-refused-decision condition)))
      (ok (typep decision 'static:static-decision))
      (ok (not (static:static-decision-allowed-p decision)))
      (ok (eq reason (static:static-decision-refusal decision))))
    ;; the report names the reason and nothing the request sent
    (ok (search (string-downcase (symbol-name reason))
                (string-downcase (princ-to-string condition))))
    (ok (not (search "secret" (princ-to-string condition))))))

(deftest an-unhandled-refusal-changes-nothing
  ;; no handler at all: SIGNAL returns, the request is answered
  (let* ((static (app (shared-root :memory)))
         (response (funcall static (env "/../secret.txt"))))
    (ok (eql 404 (first response))))
  ;; a handler that declines changes nothing either
  (let* ((seen 0)
         (response (handler-bind ((static:static-request-refused
                                    (lambda (c) (declare (ignore c)) (incf seen))))
                     (funcall (app (shared-root :memory)) (env "/.env")))))
    (ok (eql 1 seen))
    (ok (eql 404 (first response)))))

(deftest what-is-missing-is-not-a-refusal
  (dolist (uri '("/nope" "/docs/" "/hello.txt/" "/a/b/c"))
    (ok (null (reply-refusals (request (app (shared-root :memory)) uri))))))

;;; Decisions and explanations (policy-protocol)

(deftest-parametrize decisions
    ((uri name allowed-p refusal)
     ("/hello.txt" "hello.txt" t nil)
     ("/assets/app.js" "assets/app.js" t nil)
     ("/assets/" "assets/" t nil)
     ("/" "" t nil)
     ("/sp%20ace.txt?x=1" "sp ace.txt" t nil)
     ;; no filesystem call: a missing name is allowed
     ("/no/such/file.txt" "no/such/file.txt" t nil)
     ("/.env" ".env" nil :policy)
     ("/.git/config" ".git/config" nil :policy)
     ("/assets/.hidden.js" "assets/.hidden.js" nil :policy)
     ("/../secret.txt" nil nil :traversal)
     ("/a%2fb" nil nil :traversal)
     ("/a\\b" nil nil :traversal)
     ("/a:b" nil nil :traversal)
     ("/a." nil nil :traversal)
     ("//a" nil nil :traversal)
     ("/%00" nil nil :malformed)
     ("/%ff" nil nil :malformed)
     ("/%zz" nil nil :malformed))
  (let* ((h (handler))
         (signalled 0)
         (decision (handler-bind ((static:static-request-refused
                                    (lambda (c) (declare (ignore c)) (incf signalled))))
                     (static:static-files-decision h (clack-request uri)))))
    (ok (typep decision 'static:static-decision))
    (ok (equal name (static:static-decision-name decision)))
    (ok (eq allowed-p (and (static:static-decision-allowed-p decision) t)))
    (ok (eq refusal (static:static-decision-refusal decision)))
    ;; asking for the decision signals nothing
    (ok (eql 0 signalled))
    (if (member refusal '(:traversal :malformed))
        (ok (null (static:static-decision-policy-decision decision)))
        (ok (eq (if allowed-p :permit :forbid)
                (policy:decision-effect (static:static-decision-policy-decision decision)))))))

(deftest no-decision-for-what-is-not-a-file-request
  (let ((h (handler :static-prefix "/static")))
    (ok (null (static:static-files-decision h (clack-request "/static/hello.txt" :method :post))))
    (ok (null (static:static-files-decision h (clack-request "/hello.txt"))))
    (ok (null (static:static-files-decision h (clack-request "/staticfoo/x"))))
    (ok (null (explain-or-nil h "/hello.txt")))
    (ok (static:static-files-decision h (clack-request "/static/hello.txt")))
    (ok (static:static-files-decision h (clack-request "/static/hello.txt" :method :head)))))

(defun explain-or-nil (handler uri)
  (static:explain-static-files handler (clack-request uri)))

(deftest the-deciding-rule-is-named
  (let* ((h (handler))
         (hidden (static:static-decision-policy-decision
                  (static:static-files-decision h (clack-request "/.env"))))
         (served (static:static-decision-policy-decision
                  (static:static-files-decision h (clack-request "/hello.txt")))))
    (ok (eq :forbid (policy:decision-effect hidden)))
    (ok (equal "hidden" (policy:policy-rule-id (policy:decision-rule hidden))))
    (ok (equal ".env" (policy:decision-resource hidden)))
    (ok (eq :permit (policy:decision-effect served)))
    (ok (equal "served" (policy:policy-rule-id (policy:decision-rule served))))
    (ok (policy:decision-default-p served))))

(deftest the-policy-is-layered
  (let ((request (clack-request "/hello.txt")))
    (let ((p (static:static-files-policy (handler) request)))
      (ok (typep p 'policy:layered-policy))
      (ok (eql 1 (length (policy:layered-policy-layers p)))))
    (let* ((extra (policy:make-policy :name "extra" :rules '((forbid :id "no-maps" :resource "*.map"))))
           (p (static:static-files-policy (handler :static-policy extra) request)))
      (ok (typep p 'policy:layered-policy))
      (ok (eql 2 (length (policy:layered-policy-layers p))))
      ;; the options' layer is the outer one
      (ok (eq extra (second (policy:layered-policy-layers p)))))
    ;; with hidden names shown the options' layer has no rule left
    (let ((p (static:static-files-policy (handler :static-hidden t) request)))
      (ok (null (policy:policy-rules (first (policy:layered-policy-layers p))))))
    (let ((p (static:static-files-policy (handler) request)))
      (ok (equal '("hidden")
                 (mapcar #'policy:policy-rule-id
                         (policy:policy-rules (first (policy:layered-policy-layers p)))))))))

(policy:defpolicy no-source-maps ()
  (forbid :id "no-maps" :resource "*.map" :feedback "source maps are not public")
  (forbid :id "no-docs" :resource (:path "docs"))
  ;; a permit in an inner layer changes nothing
  (permit :id "show-env" :resource ".env")
  (permit :id "show-hidden" :when (hidden)))

(deftest an-inner-policy-only-tightens
  (dolist (policy (list 'no-source-maps (policy:find-policy 'no-source-maps)))
    (dolist (kind *kinds*)
      (let ((static (app (shared-root kind) :policy policy)))
        (testing "its forbids refuse"
          (let ((reply (request static "/main.dart.js.map")))
            (ok (eql 404 (reply-status reply)))
            (ok (equal '(:policy) (reply-refusals reply)))
            (ok (equal "no-maps"
                       (policy:policy-rule-id
                        (policy:decision-rule
                         (static:static-decision-policy-decision
                          (static:static-request-refused-decision
                           (first (reply-conditions reply)))))))))
          (ok (eql 404 (reply-status (request static "/docs/readme.txt")))))
        (testing "its permits do not show what the options hide"
          (dolist (path '("/.env" "/.git/config" "/assets/.hidden.js"))
            (let ((reply (request static path)))
              (ok (eql 404 (reply-status reply)))
              (ok (not (leak-p reply))))))
        (testing "the rest is served"
          (ok (eql 200 (reply-status (request static "/main.dart.js"))))
          (ok (eql 200 (reply-status (request static "/hello.txt")))))))))

(deftest an-inner-policy-covers-index-files
  (let* ((policy (policy:make-policy :name "no-index"
                                     :rules '((forbid :id "no-index" :resource "assets/index.html"))))
         (static (app (shared-root :memory) :policy policy)))
    (ok (eql 404 (reply-status (request static "/assets/index.html"))))
    (ok (eql 404 (reply-status (request static "/assets/"))))
    (ok (eql 404 (reply-status (request static "/assets"))))
    (ok (eql 200 (reply-status (request static "/"))))))

(deftest explanations
  (let ((h (handler)))
    (testing "a hidden name"
      (let ((text (explain-or-nil h "/.env")))
        (ok (stringp text))
        (ok (search "forbid" text))
        (ok (search "hidden" text))
        (ok (search ".env" text))))
    (testing "a served name"
      (let ((text (explain-or-nil h "/hello.txt")))
        (ok (search "permit" text))
        (ok (search "served" text))))
    (testing "a path refused before the policy"
      (ok (search "traversal" (string-downcase (explain-or-nil h "/../secret.txt"))))
      (ok (search "malformed" (string-downcase (explain-or-nil h "/%00"))))
      (ok (not (search "secret" (explain-or-nil h "/../secret.txt")))))
    (testing "to a stream"
      (let* ((result :unset)
             (text (with-output-to-string (stream)
                     (setf result (static:explain-static-files h (clack-request "/.env") stream)))))
        (ok (null result))
        (ok (equal text (explain-or-nil h "/.env")))))
    (testing "an inner layer's rule"
      (let ((text (explain-or-nil (handler :static-policy 'no-source-maps) "/app.js.map")))
        (ok (search "no-maps" text))
        (ok (search "forbid" text))))))
