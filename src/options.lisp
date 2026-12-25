;;;; The options of STATIC-FILES-HANDLER: one check per initarg, one loop with
;;;; STORE-VALUE around them (static.lisp's header, Initargs).
;;;;
;;;; A check takes the value given and returns (values normal-form T), or
;;;; (values NIL NIL expected-type).

(in-package #:middleware-static)

(defun check-root (value)
  (if (typep value '(or cl-stack-pathlib:path pathname string))
      (values (cl-stack-pathlib:ensure-path value) t)
      (values nil nil '(or cl-stack-pathlib:path pathname string))))

(defun prefix-segments (prefix)
  "The segments of a prefix in normal form."
  (if (string= prefix "/") '() (split-segments (subseq prefix 1))))

(defun prefix-segment-p (segment)
  (and (plusp (length segment))
       (not (member segment '("." "..") :test #'string=))
       (notany (lambda (char) (or (control-char-p char) (find char "\\?#%")))
               segment)))

(defun drop-trailing-slash (string)
  "STRING without one trailing \"/\"; \"/\" itself stays."
  (let ((end (1- (length string))))
    (if (and (plusp end) (char= #\/ (char string end)))
        (subseq string 0 end)
        string)))

(defun prefix-string-p (value)
  "True when VALUE is a :STATIC-PREFIX, with or without the trailing \"/\"."
  (and (stringp value)
       (plusp (length value))
       (char= #\/ (char value 0))
       (or (string= value "/")
           (every #'prefix-segment-p
                  (split-segments (subseq (drop-trailing-slash value) 1))))))

(defun check-prefix (value)
  (if (prefix-string-p value)
      (values (drop-trailing-slash value) t)
      (values nil nil '(satisfies prefix-string-p))))

(defun check-index (value)
  (let ((names (if (stringp value) (list value) value)))
    (if (loop for tail = names then (rest tail)
              while (consp tail)
              always (valid-segment-p (first tail))
              finally (return (null tail)))
        (values (copy-list names) t)
        (values nil nil '(or string list)))))

(defun check-policy (value)
  (if (or (typep value '(or null policy-protocol:policy policy-protocol:layered-policy))
          (and (symbolp value) (policy-protocol:find-policy value)))
      (values value t)
      (values nil nil
              '(or null symbol policy-protocol:policy policy-protocol:layered-policy))))

(defun check-cache-control (value)
  (if (or (typep value '(or null function))
          (and (stringp value)
               (notany (lambda (char) (member (char-code char) '(0 10 13))) value)))
      (values value t)
      (values nil nil '(or null string function))))

(defun check-etag (value)
  (if (member value '(:content :stat nil))
      (values value t)
      (values nil nil '(member :content :stat nil))))

(defun check-chunk-size (value)
  (if (typep value '(integer 1))
      (values value t)
      (values nil nil '(integer 1))))

(defparameter *option-checks*
  '((:static-root %static-root check-root)
    (:static-prefix %static-prefix check-prefix)
    (:static-index %static-index check-index)
    (:static-policy %static-policy check-policy)
    (:static-cache-control %static-cache-control check-cache-control)
    (:static-etag %static-etag check-etag)
    (:static-chunk-size %static-chunk-size check-chunk-size))
  "(initarg slot check) of every option that is checked.")

(defun read-option-value ()
  (format *query-io* "~&New value (evaluated): ")
  (force-output *query-io*)
  (list (eval (read *query-io*))))

(defun checked-option (option value check)
  "The normal form of VALUE. While CHECK refuses it, STATIC-OPTION-ERROR with
STORE-VALUE; the value stored is checked in turn."
  (loop
    (multiple-value-bind (normal valid-p expected) (funcall check value)
      (when valid-p (return normal))
      (setf value
            (restart-case (error 'static-option-error
                                 :option option :datum value :expected-type expected)
              (store-value (new)
                :report (lambda (stream) (format stream "Supply a new value for ~S." option))
                :interactive read-option-value
                new))))))
