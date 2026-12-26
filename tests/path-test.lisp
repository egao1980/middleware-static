;;;; The path table: what a request path may reach. Every row asserts the
;;;; status, that no marker placed outside the root, in a hidden file or in a
;;;; sibling-named file appears in the response, and the refusal signalled.
;;;; The app is STATIC-FILES-APP with no inner app, so "not served" is 404.

(in-package #:middleware-static/tests)

(defun check-path (kind path status reason &rest app-options)
  "Request PATH from the shared tree KIND. REASON: a refusal reason, NIL (none
signalled) or :ANY (not asserted)."
  (let ((reply (request (apply #'app (shared-root kind) app-options) path)))
    (testing (format nil "~S on the ~(~A~) filesystem" path kind)
      (ok (eql status (reply-status reply)))
      (ok (not (leak-p reply)))
      (ok (null (header reply :location)))
      (unless (eq reason :any)
        (ok (equal (if reason (list reason) '()) (reply-refusals reply)))))
    reply))

;;; Names that are served: the table below is not vacuous.

(deftest-parametrize served-names
    ((path name)
     ("/hello.txt" "hello.txt")
     ("/assets/app.js" "assets/app.js")
     ("/assets/fonts/Inter.woff2" "assets/fonts/Inter.woff2")
     ("/%68ello.txt" "hello.txt")                  ; an escaped unreserved character
     ("/hello%2Etxt" "hello.txt")
     ("/sp%20ace.txt" "sp ace.txt")
     ("/caf%C3%A9.txt" "café.txt")
     ("/caf%c3%a9.txt" "café.txt")
     ("/a+b.txt" "a+b.txt")                         ; "+" is not a space
     ("/a%2Bb.txt" "a+b.txt")
     ("/100%25.txt" "100%.txt")
     ("/hello.txt?download=1" "hello.txt")
     ("/hello.txt?x=../../secret.txt" "hello.txt")  ; the query is not a path
     ("/hello.txt?" "hello.txt"))
  (dolist (kind *kinds*)
    (let ((reply (check-path kind path 200 nil)))
      (ok (equalp (file-content name) (reply-body reply))))))

;;; Refused or missing: 404, no marker, the reason.

(deftest-parametrize hostile-paths
    ((path reason)
     ;; ".." and ".", plain and escaped: never resolved, also when the result
     ;; would stay inside the root
     ("/../secret.txt" :traversal)
     ("/../../secret.txt" :traversal)
     ("/assets/../../secret.txt" :traversal)
     ("/assets/../hello.txt" :traversal)
     ("/./hello.txt" :traversal)
     ("/assets/./app.js" :traversal)
     ("/.." :traversal)
     ("/../" :traversal)
     ("/." :traversal)
     ("/%2e%2e/secret.txt" :traversal)
     ("/%2E%2E/secret.txt" :traversal)
     ("/.%2e/secret.txt" :traversal)
     ("/%2e./secret.txt" :traversal)
     ("/assets/%2e%2e/%2e%2e/secret.txt" :traversal)
     ("/%2e/hello.txt" :traversal)
     ("/../www-secret/leak.txt" :traversal)
     ("/..../secret.txt" :traversal)
     ("/.../secret.txt" :traversal)
     ;; decoded once only: these are plain names that do not exist
     ("/%252e%252e/secret.txt" nil)
     ("/%252e%252e%252fsecret.txt" nil)
     ("/x..%252fsecret.txt" nil)
     ("/..;/secret.txt" :policy)
     ("/..%3b/secret.txt" :policy)
     ("/..%252fsecret.txt" :policy)
     ;; an escaped "/" is not a separator, and never part of a name
     ("/..%2fsecret.txt" :traversal)
     ("/..%2Fsecret.txt" :traversal)
     ("/%2e%2e%2fsecret.txt" :traversal)
     ("/%2e%2e%2f%2e%2e%2fsecret.txt" :traversal)
     ("/assets%2fapp.js" :traversal)
     ("/assets%2Fapp.js" :traversal)
     ("/%2fetc%2fpasswd" :traversal)
     ;; backslashes, literal and escaped
     ("/..\\secret.txt" :traversal)
     ("/..%5csecret.txt" :traversal)
     ("/..%5Csecret.txt" :traversal)
     ("/assets\\app.js" :traversal)
     ("/assets%5capp.js" :traversal)
     ("/..\\..\\secret.txt" :traversal)
     ("/%5c%5cserver%5cshare%5csecret.txt" :traversal)
     ("/%5c%5c%3f%5cC%3a%5cWindows%5cwin.ini" :traversal)
     ("/\\\\?\\C:\\Windows\\win.ini" :traversal)
     ;; empty segments: "//" is not "/"
     ("//secret.txt" :traversal)
     ("//hello.txt" :traversal)
     ("/assets//app.js" :traversal)
     ("///" :traversal)
     ("//etc/passwd" :traversal)
     ("//evil.example" :traversal)
     ("//evil.example/" :traversal)
     ("/\\evil.example/" :traversal)
     ("/%5cevil.example/" :traversal)
     ("/%2f%2fevil.example/" :traversal)
     ;; a drive, a stream, a device with a colon
     ("/C:/Windows/win.ini" :traversal)
     ("/c:/Windows/win.ini" :traversal)
     ("/C%3A/Windows/win.ini" :traversal)
     ("/c:secret.txt" :traversal)
     ("/C:" :traversal)
     ("/hello.txt::$DATA" :traversal)
     ("/hello.txt%3A%3A$DATA" :traversal)
     ("/hello.txt:stream" :traversal)
     ("/.env::$DATA" :traversal)
     ("/assets::$INDEX_ALLOCATION/app.js" :traversal)
     ("/CON:" :traversal)
     ("/NUL:" :traversal)
     ;; a trailing dot or space: Windows opens the name without it
     ("/hello.txt." :traversal)
     ("/hello.txt.." :traversal)
     ("/hello.txt%2e" :traversal)
     ("/hello.txt%20" :traversal)
     ("/hello.txt.%20." :traversal)
     ("/assets./app.js" :traversal)
     ("/assets%20/app.js" :traversal)
     ("/.env." :traversal)
     ;; NUL, control characters, bad escapes, bad UTF-8, raw non-ASCII
     ("/%00" :malformed)
     ("/hello.txt%00" :malformed)
     ("/hello.txt%00.html" :malformed)
     ("/%00/../secret.txt" :malformed)
     ("/hello%0a.txt" :malformed)
     ("/hello%0d%0a.txt" :malformed)
     ("/hello%09.txt" :malformed)
     ("/hello%7f.txt" :malformed)
     ("/%zz" :malformed)
     ("/%" :malformed)
     ("/%2" :malformed)
     ("/hello.txt%" :malformed)
     ("/%ff" :malformed)
     ("/%c0%ae%c0%ae/secret.txt" :malformed)       ; overlong ".."
     ("/%c0%af" :malformed)                         ; overlong "/"
     ("/%e0%80%ae" :malformed)
     ("/%ed%a0%80" :malformed)                      ; a surrogate
     ("/caf%e9.txt" :malformed)                     ; Latin-1, not UTF-8
     ("/café.txt" :malformed)                       ; not escaped
     ;; hidden names, at any depth, however written
     ("/.env" :policy)
     ("/%2eenv" :policy)
     ("/%2Eenv" :policy)
     ("/.secretenv" :policy)
     ("/.git/config" :policy)
     ("/.git/" :policy)
     ("/.git" :policy)
     ("/.well-known/x.txt" :policy)
     ("/assets/.hidden.js" :policy)
     ("/assets/%2ehidden.js" :policy)
     ("/.ENV" :policy)
     ("/.Git/config" :policy)
     ("/.GIT/config" :policy)
     ("/.nothing-here" :policy)
     ;; plain names that are not there
     ("/nope.txt" nil)
     ("/etc/passwd" nil)
     ("/secret.txt" nil)
     ("/leak.txt" nil)                              ; root + "leak.txt" is not "wwwleak.txt"
     ("/-secret/leak.txt" nil)                      ; nor is root + "-secret" a sibling
     ("/www/hello.txt" nil)
     ("/hello.txt/" nil)                            ; a file is not a directory
     ("/hello.txt/x" nil)
     ("/index.html/" nil)
     ("/hello.txt#fragment" nil)
     ("/hello.txt;v=1" nil)
     ("/~" nil)
     ("/%7e/secret.txt" nil))
  (dolist (kind *kinds*)
    (check-path kind path 404 reason)))

;;; Names only a memory filesystem can hold: inside the root, never served.

(deftest-parametrize odd-names-are-never-served
    ((path)
     ("/trail.")
     ("/trail%2e")
     ("/space%20")
     ("/a:b")
     ("/a%3Ab")
     ("/back\\slash.txt")
     ("/back%5Cslash.txt")
     ("/back%5cslash.txt"))
  (check-path :odd path 404 :traversal)
  ;; also when hidden names are shown: the syntax comes before the policy
  (check-path :odd path 404 :traversal :hidden t))

;;; Device names: no entry of the directory has that name. On Windows the OS
;;; would open the device; nothing may hang or be served. There pathlib refuses
;;; the name before any system call, elsewhere it is a name that is not there.

(deftest-parametrize device-names
    ((path)
     ("/CON") ("/con") ("/NUL") ("/nul") ("/AUX") ("/PRN") ("/COM1") ("/LPT1")
     ("/CONIN$") ("/CONOUT$")
     ("/con.txt") ("/NUL.txt") ("/aux.html") ("/COM1.js")
     ("/assets/NUL") ("/assets/con.js"))
  (dolist (kind *kinds*)
    (check-path kind path 404 (if (and (eq kind :local) (windows-p)) :alias nil))))

;;; Names the filesystem reaches under another spelling. A row is run when the
;;; local filesystem really opens ALIAS as the file (Windows: any case, 8.3
;;; short names; macOS: any case); elsewhere there is nothing to refuse and the
;;; row is skipped, saying so.

(defun alias-reaches-p (root alias)
  "True when the filesystem itself opens ALIAS under ROOT."
  (handler-case (pl:file-p (child root alias))
    (pl:path-error () nil)))

(deftest-parametrize aliases-of-a-name
    ((alias path)
     ("HELLO.TXT" "/HELLO.TXT")
     ("Hello.txt" "/Hello.txt")
     ("INDEX.HTML" "/INDEX.HTML")
     ("assets/APP.JS" "/assets/APP.JS")
     ("ASSETS/app.js" "/ASSETS/app.js")
     ("Assets/Fonts/inter.woff2" "/Assets/Fonts/inter.woff2")
     ("LONGFI~1.HTM" "/LONGFI~1.HTM")              ; 8.3 name of longfilename.html
     ("longfi~1.htm" "/longfi~1.htm")
     ("SECRET~1" "/SECRET~1")                      ; 8.3 name of .secretenv: no leading dot
     ("GIT~1/config" "/GIT~1/config")              ; 8.3 name of .git
     ("WELL-K~1/x.txt" "/WELL-K~1/x.txt"))
  (let ((root (shared-root :local)))
    (cond ((alias-reaches-p root alias)
           (let ((reply (check-path :local path 404 :alias)))
             (ok (null (header reply :etag)))))
          (t
           ;; still not served, whatever the filesystem
           (check-path :local path 404 nil)
           (skip (format nil "this filesystem does not open ~S as an existing file: no alias to refuse"
                         alias))))))

(deftest an-alias-of-a-directory-is-not-redirected
  (let ((root (shared-root :local)))
    (if (alias-reaches-p root "ASSETS/app.js")
        (progn (check-path :local "/ASSETS" 404 :alias)
               (check-path :local "/ASSETS/" 404 :alias))
        (skip "this filesystem is case-sensitive: /ASSETS is a missing name"))))

;;; A link out of the root (a junction on Windows, a symlink elsewhere).

(defun native (path)
  (uiop:native-namestring (pl:path-pathname path)))

(defun make-directory-link (link target)
  "Make LINK a link to the directory TARGET. → true when it exists afterwards."
  (handler-case
      (progn
        (if (windows-p)
            ;; a junction needs no privilege; a symlink does
            (uiop:run-program (list "cmd" "/c" "mklink" "/J" (native link) (native target))
                              :ignore-error-status t)
            (pl:create-symlink link target))
        (pl:symlink-p link))
    (error () nil)))

(defun remove-directory-link (link)
  (ignore-errors
   (if (windows-p)
       (uiop:run-program (list "cmd" "/c" "rmdir" (native link)) :ignore-error-status t)
       (pl:unlink link))))

(deftest a-link-out-of-the-root-is-not-followed
  (with-local-tree (root base)
    (let ((link (pl:join root "out")))
      (unwind-protect
           (if (make-directory-link link (pl:join base "www-secret"))
               (let ((static (app root)))
                 (dolist (path '("/out/leak.txt" "/out/" "/out"))
                   (let ((reply (request static path)))
                     (testing path
                       (ok (eql 404 (reply-status reply)))
                       (ok (not (leak-p reply)))
                       (ok (null (header reply :location)))
                       (ok (equal '(:escape) (reply-refusals reply))))))
                 ;; the tree beside the link is still served
                 (ok (eql 200 (reply-status (request static "/hello.txt")))))
               (skip "no directory link could be made here (mklink /J or symlink failed)"))
        (remove-directory-link link)))))

(deftest a-file-link-out-of-the-root-is-not-followed
  (if (windows-p)
      (skip "pathlib cannot make a file symlink on Windows (FS-CREATE-SYMLINK unsupported); the junction test covers links")
      (with-local-tree (root base)
        (let ((link (pl:join root "passwd.txt")))
          (pl:create-symlink link (pl:join base "secret.txt"))
          (let ((reply (request (app root) "/passwd.txt")))
            (ok (eql 404 (reply-status reply)))
            (ok (not (leak-p reply)))
            (ok (equal '(:escape) (reply-refusals reply))))))))

(deftest a-link-does-not-serve-what-the-policy-refuses
  ;; middleware-static#5: the policy is asked about the target's name too
  (if (windows-p)
      (skip "any link is refused on Windows")
      (with-local-tree (root)
        (flet ((link (name target)
                 (pl:create-symlink (pl:join root name) (pl:path target))))
          (link "envlink" ".env")
          (link "gitlink" ".git")
          (link "manual" "docs")
          (link "manual.txt" "docs/readme.txt")
          (link "greeting.txt" "hello.txt")
          (link "static" "assets")
          (link "shown" "my dir")
          (link "docs/index.html" ".env"))
        (let ((static (app root :policy (policy:make-policy
                                         :name "no-docs"
                                         :rules '((forbid :id "docs" :resource "docs/*")
                                                  (forbid :id "assets" :resource "assets/*"))))))
          (dolist (path '("/envlink" "/gitlink/config" "/manual/readme.txt" "/manual.txt"
                          "/static/app.js"))
            (let ((reply (request static path)))
              (testing path
                (ok (eql 404 (reply-status reply)))
                (ok (not (leak-p reply)))
                (ok (null (header reply :etag)))
                (ok (equal '(:policy) (reply-refusals reply))))))
          (testing "an index file reached through a link is passed over"
            (dolist (path '("/static/" "/static"))
              (let ((reply (request static path)))
                (ok (eql 404 (reply-status reply)))
                (ok (null (header reply :location))))))
          (testing "a link to what the policy permits is served"
            (ok (equal "hello, static world" (body-string (request static "/greeting.txt"))))
            (ok (eql 200 (reply-status (request static "/shown/"))))))
        (testing "an index file that is a link to a hidden file"
          (let ((reply (request (app root) "/docs/")))
            (ok (eql 404 (reply-status reply)))
            (ok (not (leak-p reply)))))
        (testing "with :HIDDEN the link to a hidden file is served"
          (ok (eql 200 (reply-status (request (app root :hidden t) "/envlink"))))))))

;;; The prefix is matched by segment, and the root by directory.

(deftest-parametrize prefix
    ((path status served-name reason)
     ("/static/hello.txt" 200 "hello.txt" nil)
     ("/static/assets/app.js" 200 "assets/app.js" nil)
     ("/static/" 200 "index.html" nil)
     ("/%73tatic/hello.txt" 200 "hello.txt" nil)   ; the prefix is compared decoded
     ("/static/hello.txt?v=2" 200 "hello.txt" nil)
     ;; not under the prefix: the terminal's 404, nothing signalled
     ("/hello.txt" 404 nil nil)
     ("/" 404 nil nil)
     ("/staticfoo/hello.txt" 404 nil nil)
     ("/static-secret/leak.txt" 404 nil nil)
     ("/statichello.txt" 404 nil nil)
     ("/Static/hello.txt" 404 nil nil)
     ("/STATIC/hello.txt" 404 nil nil)
     ("/static%2fhello.txt" 404 nil nil)
     ("/static%2f..%2fsecret.txt" 404 nil nil)
     ("/other/static/hello.txt" 404 nil nil)
     ("//static/hello.txt" 404 nil nil)
     ("/../static/hello.txt" 404 nil nil)
     ("/%zz/static/hello.txt" 404 nil nil)
     ;; under the prefix: the rules of the table above
     ("/static/../secret.txt" 404 nil :traversal)
     ("/static/../static/hello.txt" 404 nil :traversal)
     ("/static/..%2f..%2fsecret.txt" 404 nil :traversal)
     ("/static//hello.txt" 404 nil :traversal)
     ("/static/%00" 404 nil :malformed)
     ("/static/.env" 404 nil :policy)
     ("/static/nope" 404 nil nil))
  (dolist (kind *kinds*)
    (let ((reply (request (app (shared-root kind) :prefix "/static") path)))
      (testing (format nil "~S on the ~(~A~) filesystem" path kind)
        (ok (eql status (reply-status reply)))
        (ok (not (leak-p reply)))
        (ok (equal (if reason (list reason) '()) (reply-refusals reply)))
        (when served-name
          (ok (equalp (file-content served-name) (reply-body reply))))))))

(deftest a-prefix-of-two-segments
  (let ((static (app (shared-root :memory) :prefix "/app/v1/")))
    (ok (eql 200 (reply-status (request static "/app/v1/hello.txt"))))
    (ok (eql 200 (reply-status (request static "/app/v1/"))))
    (ok (equal "/app/v1/" (header (request static "/app/v1") :location)))
    (ok (eql 404 (reply-status (request static "/app/hello.txt"))))
    (ok (eql 404 (reply-status (request static "/app/v1x/hello.txt"))))
    (ok (eql 404 (reply-status (request static "/v1/hello.txt"))))))

(deftest-parametrize request-targets-that-are-not-paths
    ((target)
     ("*")
     ("http://127.0.0.1/hello.txt")
     ("http://evil.example/../secret.txt")
     ("hello.txt")
     ("")
     ("?x"))
  (dolist (kind *kinds*)
    (let ((reply (call-app (app (shared-root kind))
                           (list* :request-uri target (env "/hello.txt")))))
      (ok (eql 404 (reply-status reply)))
      (ok (not (leak-p reply)))
      (ok (null (reply-refusals reply))))))

(deftest the-path-is-the-raw-request-uri-not-path-info
  ;; a backend that decoded :PATH-INFO to a servable name changes nothing
  (let* ((static (app (shared-root :memory)))
         (reply (call-app static (list* :path-info "/hello.txt"
                                        (env "/..%2fsecret.txt"))))
         (reply2 (call-app static (list* :path-info "/nope" (env "/hello.txt")))))
    (ok (eql 404 (reply-status reply)))
    (ok (equal '(:traversal) (reply-refusals reply)))
    (ok (eql 200 (reply-status reply2)))
    (ok (equalp (file-content "hello.txt") (reply-body reply2)))))
