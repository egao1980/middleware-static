;;;; Conditional requests (RFC 9110 13) and ranges (RFC 9110 14).
;;;; The file is alpha.txt: the 26 letters, modified at +MTIME+.

(in-package #:middleware-static/tests)

(defvar *dated-root* nil)

(defun dated-root ()
  "A memory tree, never changed, whose files were all modified at +MTIME+."
  (or *dated-root* (setf *dated-root* (dated-memory-tree))))

(defun alpha-etag () (strong-etag (utf8 +alphabet+)))

(defun alpha (&rest headers)
  "GET /alpha.txt with HEADERS (a plist of lowercase names and values)."
  (request (app (dated-root)) "/alpha.txt" :headers headers))

(defun weak (etag) (concatenate 'string "W/" etag))

(defun check-304 (reply)
  (ok (eql 304 (reply-status reply)))
  (ok (equal '(:etag :last-modified :cache-control) (header-names reply)))
  (ok (equal (alpha-etag) (header reply :etag)))
  (ok (equal +mtime-date+ (header reply :last-modified)))
  (ok (equal "no-cache" (header reply :cache-control)))
  (ok (eq :vector (reply-shape reply)))
  (ok (eql 0 (length (reply-body reply)))))

(defun check-full (reply)
  (ok (eql 200 (reply-status reply)))
  (ok (eql 26 (header reply :content-length)))
  (ok (null (header reply :content-range)))
  (ok (equalp (utf8 +alphabet+) (reply-body reply))))

;;; If-None-Match

(deftest-parametrize if-none-match
    ((value status)
     ((alpha-etag) 304)
     ((weak (alpha-etag)) 304)                      ; weak comparison
     ("*" 304)
     (" * " 304)
     ((format nil "\"other\", ~A" (alpha-etag)) 304)
     ((format nil "\"a\", W/\"b\" , ~A, \"c\"" (weak (alpha-etag))) 304)
     ((format nil "~A,\"x\"" (alpha-etag)) 304)
     ((format nil "\"with, comma\", ~A" (alpha-etag)) 304)
     ("\"other\"" 200)
     ("W/\"other\"" 200)
     ("\"a\", \"b\", \"c\"" 200)
     ((string-trim "\"" (alpha-etag)) 200)          ; the hash without its quotes
     ((string-upcase (alpha-etag)) 200)             ; entity-tags are case-sensitive
     ((format nil "\"x~A" (subseq (alpha-etag) 1)) 200)
     ("" 200)
     ((format nil "bad, ~A" (alpha-etag)) 304)      ; a malformed member is dropped
     ("**" 200))
  (let ((reply (alpha "if-none-match" value)))
    (ok (eql status (reply-status reply)))
    (if (eql status 304)
        (check-304 reply)
        (check-full reply))))

(deftest if-none-match-on-what-is-not-served
  (dolist (path '("/nope" "/.env" "/../secret.txt" "/docs/"))
    (let ((reply (request (app (dated-root)) path :headers '("if-none-match" "*"))))
      (ok (eql 404 (reply-status reply)))
      (ok (not (leak-p reply))))))

(deftest if-none-match-with-head
  (let ((reply (request (app (dated-root)) "/alpha.txt"
                        :method :head :headers (list "if-none-match" (alpha-etag)))))
    (check-304 reply)))

(deftest if-none-match-on-an-index-file
  (let* ((static (app (dated-root)))
         (etag (header (request static "/") :etag))
         (reply (request static "/" :headers (list "if-none-match" etag))))
    (ok (equal (strong-etag (file-content "index.html")) etag))
    (ok (eql 304 (reply-status reply)))
    (ok (eql 0 (length (reply-body reply))))))

(deftest a-304-has-the-cache-control-of-the-200
  (let ((reply (request (app (dated-root) :cache-control (lambda (name) (format nil "x-~A" name)))
                        "/alpha.txt" :headers '("if-none-match" "*"))))
    (ok (eql 304 (reply-status reply)))
    (ok (equal "x-alpha.txt" (header reply :cache-control))))
  (let ((reply (request (app (dated-root) :cache-control nil)
                        "/alpha.txt" :headers '("if-none-match" "*"))))
    (ok (eql 304 (reply-status reply)))
    (ok (equal '(:etag :last-modified) (header-names reply)))))

;;; If-Modified-Since

(deftest-parametrize if-modified-since
    ((value status)
     ("Sun, 06 Nov 1994 08:49:37 GMT" 304)          ; the modification time itself
     ("Sun, 06 Nov 1994 08:49:38 GMT" 304)
     ("Mon, 07 Nov 1994 00:00:00 GMT" 304)
     ("Fri, 25 Dec 2026 12:00:00 GMT" 304)
     ("Sun, 06 Nov 1994 08:49:36 GMT" 200)          ; one second before
     ("Sat, 05 Nov 1994 08:49:37 GMT" 200)
     ("Thu, 01 Jan 1970 00:00:00 GMT" 200)
     ;; values that are not an IMF-fixdate are ignored
     ("" 200)
     ("yesterday" 200)
     ("784111777" 200)
     ("Sun, 06 Nov 1994 08:49:37" 200)
     ("Mon, 06 Nov 1994 08:49:38 GMT" 200)          ; the day name does not match
     ("2026-12-25T12:00:00Z" 200))
  (let ((reply (alpha "if-modified-since" value)))
    (ok (eql status (reply-status reply)))
    (if (eql status 304)
        (check-304 reply)
        (check-full reply))))

(deftest if-none-match-comes-before-if-modified-since
  ;; RFC 9110 13.2.2: with If-None-Match present, If-Modified-Since is not evaluated
  (testing "no match, not modified since: the 200"
    (check-full (alpha "if-none-match" "\"other\""
                       "if-modified-since" "Fri, 25 Dec 2026 12:00:00 GMT")))
  (testing "a match, modified since: the 304"
    (check-304 (alpha "if-none-match" (alpha-etag)
                      "if-modified-since" "Thu, 01 Jan 1970 00:00:00 GMT")))
  (testing "an empty If-None-Match is still present"
    (check-full (alpha "if-none-match" ""
                       "if-modified-since" "Fri, 25 Dec 2026 12:00:00 GMT"))))

(deftest conditions-without-an-etag
  (let ((static (app (dated-root) :etag nil)))
    (flet ((status (&rest headers)
             (reply-status (request static "/alpha.txt" :headers headers))))
      (ok (eql 200 (status "if-none-match" (alpha-etag))))
      (ok (eql 200 (status "if-none-match" "\"x\"")))
      (ok (eql 304 (status "if-none-match" "*")))
      (ok (eql 304 (status "if-modified-since" +mtime-date+)))
      (ok (eql 200 (status "if-modified-since" "Sun, 06 Nov 1994 08:49:36 GMT"))))
    (let ((reply (request static "/alpha.txt" :headers (list "if-modified-since" +mtime-date+))))
      (ok (equal '(:last-modified :cache-control) (header-names reply))))))

(deftest conditions-with-the-stat-etag
  (let* ((static (app (dated-root) :etag :stat))
         (etag (header (request static "/alpha.txt") :etag)))
    (flet ((status (&rest headers)
             (reply-status (request static "/alpha.txt" :headers headers))))
      (ok (eql 304 (status "if-none-match" etag)))
      ;; weak comparison: the opaque tag alone matches too
      (ok (eql 304 (status "if-none-match" (subseq etag 2))))
      (ok (eql 200 (status "if-none-match" (alpha-etag))))
      (ok (eql 304 (status "if-modified-since" +mtime-date+))))))

;;; Range

(deftest-parametrize single-ranges
    ((range first last)
     ("bytes=0-0" 0 0)
     ("bytes=0-4" 0 4)
     ("bytes=1-1" 1 1)
     ("bytes=5-9" 5 9)
     ("bytes=5-" 5 25)
     ("bytes=0-" 0 25)
     ("bytes=25-" 25 25)
     ("bytes=25-25" 25 25)
     ("bytes=24-25" 24 25)
     ("bytes=0-25" 0 25)
     ("bytes=20-99" 20 25)                         ; the end is clamped
     ("bytes=0-26" 0 25)
     ("bytes=-1" 25 25)
     ("bytes=-3" 23 25)
     ("bytes=-26" 0 25)
     ("bytes=-99" 0 25)                            ; a suffix longer than the file
     ("bytes= 0-4 " 0 4)                             ; white space around the range
     ("bytes=007-009" 7 9))
  (let ((reply (alpha "range" range))
        (expected (utf8 (subseq +alphabet+ first (1+ last)))))
    (ok (eql 206 (reply-status reply)))
    (ok (equal (format nil "bytes ~D-~D/26" first last) (header reply :content-range)))
    (ok (eql (length expected) (header reply :content-length)))
    (ok (equalp expected (reply-body reply)))
    (ok (equal '(:content-type :content-length :content-range :etag :last-modified
                 :accept-ranges :cache-control :x-content-type-options)
               (header-names reply)))
    (ok (equal "text/plain; charset=utf-8" (header reply :content-type)))
    (ok (equal (alpha-etag) (header reply :etag)))
    (ok (equal +mtime-date+ (header reply :last-modified)))))

(deftest-parametrize unsatisfiable-ranges
    ((range)
     ("bytes=26-") ("bytes=26-30") ("bytes=27-") ("bytes=99-") ("bytes=99-100")
     ("bytes=-0") ("bytes=99999999999999999999-"))
  (let ((reply (alpha "range" range)))
    (ok (eql 416 (reply-status reply)))
    (ok (equal "bytes */26" (header reply :content-range)))
    (ok (equal "text/plain; charset=utf-8" (header reply :content-type)))
    (ok (null (header reply :etag)))
    ;; no octet of the file
    (ok (not (search "abc" (body-string reply))))
    (ok (not (search "xyz" (body-string reply))))))

(deftest-parametrize ignored-ranges
    ((range)
     ("bytes=5-2")                                 ; first after last
     ("bytes=0-1,3-4")                             ; several ranges: not in 0.1.0
     ("bytes=0-0,-1")
     ("bytes=0-4,")
     ("items=0-4")
     ("lines=0-4")
     ("bytes=a-b")
     ("bytes=1-x")
     ("bytes=--1")
     ("bytes=-")
     ("bytes=")
     ("bytes")
     ("0-4")
     ("bytes=0x1-0x2")
     ("bytes=1.5-3")
     ("bytes=+1-3")
     (""))
  (check-full (alpha "range" range)))

(deftest ranges-of-an-empty-file
  (dolist (range '("bytes=0-" "bytes=0-0" "bytes=-5" "bytes=-0" "bytes=1-"))
    (let ((reply (request (app (dated-root)) "/empty.txt" :headers (list "range" range))))
      (testing range
        (ok (eql 416 (reply-status reply)))
        (ok (equal "bytes */0" (header reply :content-range)))))))

(deftest ranges-on-every-filesystem
  (dolist (kind *kinds*)
    (let ((reply (request (app (shared-root kind)) "/alpha.txt"
                          :headers '("range" "bytes=10-12"))))
      (ok (eql 206 (reply-status reply)))
      (ok (equalp (utf8 "klm") (reply-body reply)))
      (ok (equal "bytes 10-12/26" (header reply :content-range))))
    (let ((reply (request (app (shared-root kind)) "/main.dart.wasm"
                          :headers '("range" "bytes=-4"))))
      (ok (eql 206 (reply-status reply)))
      (ok (equalp (octets 1 0 0 0) (reply-body reply))))))

(deftest a-range-of-a-streamed-file
  (let* ((root (make-memory-tree))
         (content (pattern-octets 3000)))
    (write-file root "blob.bin" content)
    (flet ((get-range (range)
             (request (app root :chunk-size 1000) "/blob.bin" :headers (list "range" range))))
      (let ((reply (get-range "bytes=500-2999")))
        (ok (eql 206 (reply-status reply)))
        (ok (eq :stream (reply-shape reply)))
        (ok (equal '(1000 1000 500) (reply-chunks reply)))
        (ok (eql 2500 (header reply :content-length)))
        (ok (equal "bytes 500-2999/3000" (header reply :content-range)))
        (ok (equalp (subseq content 500) (reply-body reply))))
      (let ((reply (get-range "bytes=999-1999")))
        (ok (eq :stream (reply-shape reply)))
        (ok (equal '(1000 1) (reply-chunks reply)))
        (ok (equalp (subseq content 999 2000) (reply-body reply))))
      (let ((reply (get-range "bytes=1000-1999")))
        (ok (eq :vector (reply-shape reply)))
        (ok (equalp (subseq content 1000 2000) (reply-body reply)))))))

(deftest a-range-on-what-is-not-served
  (dolist (path '("/nope" "/.env" "/../secret.txt"))
    (let ((reply (request (app (dated-root)) path :headers '("range" "bytes=0-99"))))
      (ok (eql 404 (reply-status reply)))
      (ok (null (header reply :content-range)))
      (ok (not (leak-p reply))))))

(deftest preconditions-come-before-the-range
  (check-304 (alpha "range" "bytes=0-4" "if-none-match" (alpha-etag)))
  (check-304 (alpha "range" "bytes=0-4" "if-modified-since" +mtime-date+))
  (check-304 (alpha "range" "bytes=99-" "if-none-match" "*"))
  (let ((reply (alpha "range" "bytes=0-4" "if-none-match" "\"other\"")))
    (ok (eql 206 (reply-status reply)))
    (ok (equalp (utf8 "abcde") (reply-body reply)))))

;;; If-Range

(deftest-parametrize if-range
    ((value partial-p)
     ((alpha-etag) t)
     (+mtime-date+ t)
     ;; a weak tag never matches (strong comparison)
     ((weak (alpha-etag)) nil)
     ("\"other\"" nil)
     ((string-trim "\"" (alpha-etag)) nil)
     ("*" nil)
     ("" nil)
     ;; a date matches only when it is exactly the Last-Modified value
     ("Sun, 06 Nov 1994 08:49:38 GMT" nil)
     ("Sun, 06 Nov 1994 08:49:36 GMT" nil)
     ("Fri, 25 Dec 2026 12:00:00 GMT" nil)
     ("garbage" nil))
  (let ((reply (alpha "range" "bytes=2-5" "if-range" value)))
    (cond (partial-p
           (ok (eql 206 (reply-status reply)))
           (ok (equal "bytes 2-5/26" (header reply :content-range)))
           (ok (equalp (utf8 "cdef") (reply-body reply))))
          (t (check-full reply)))))

(deftest if-range-with-an-unsatisfiable-range
  ;; the validator matches: the range is evaluated, and it is unsatisfiable
  (ok (eql 416 (reply-status (alpha "range" "bytes=99-" "if-range" (alpha-etag)))))
  ;; it does not: the range is ignored
  (check-full (alpha "range" "bytes=99-" "if-range" "\"other\"")))

(deftest if-range-without-range-changes-nothing
  (check-full (alpha "if-range" (alpha-etag)))
  (check-full (alpha "if-range" "\"other\"")))

(deftest if-range-with-the-stat-etag-or-none
  (dolist (mode '(:stat nil))
    (let* ((static (app (dated-root) :etag mode))
           (etag (header (request static "/alpha.txt") :etag)))
      (flet ((status (if-range)
               (reply-status (request static "/alpha.txt"
                                      :headers (list "range" "bytes=2-5" "if-range" if-range)))))
        ;; a weak validator is never good for If-Range; the date still is
        (when etag (ok (eql 200 (status etag))))
        (ok (eql 200 (status (alpha-etag))))
        (ok (eql 206 (status +mtime-date+)))))))
