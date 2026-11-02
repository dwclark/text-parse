(defpackage :text-parse-basic
  (:use #:cl #:alexandria #:fiveam #:text-parse))

(declaim (optimize (debug 3) (safety 3) (speed 0)))

(in-package :text-parse-basic)

(defun extract-string (accum buffer start end)
  (subseq buffer start end))

(define-string-parser json-string-parser
  (getc)
  (putc-until ((#\" nil)) #\\ #.*json-escape-mapping*)
  (handle-data-event extract-string))

(define-string-parser single-quoted-string-parser
  (getc)
  (putc-until ((#\' nil)))
  (handle-data-event extract-string))

(defun accum-list (accum buffer start end)
  (push (subseq buffer start end) accum))

(define-line-parser unix-line-parser :markers #.*unix-eol* :eol accum-list :finish reverse)

(define-line-parser standard-line-parser :markers #.*standard-eol* :eol accum-list :finish reverse)

(def-suite basic-tests)
(in-suite basic-tests)

(test parse-json-string
  (is (string= (concatenate 'string "abcdef" '(#\Newline #\~ #\Form #\Return))
               (json-string-parser "\"abcdef\\n\\u007e\\f\\r\""))))

(test parse-single-quoted-string
  (is (string= "abcdef\\n\\u007e\\f\\r"
               (single-quoted-string-parser "'abcdef\\n\\u007e\\f\\r'"))))

(test parse-standard-lines
  (let ((eol '(#\Return #\Newline)))
    (is (equalp (list "ab" "cd" "ef" "gh")
                (standard-line-parser (concatenate 'string "ab" eol "cd" eol "ef" eol "gh") nil)))))

(test parse-unix-lines
  (is (equalp (list "abc" "def")
              (unix-line-parser (concatenate 'string "abc" '(#\Newline) "def") nil))))              

(test test-str->number
  (is (equal 123 (tp::str->number nil "123" 0 3)))
  (is (equal 123 (tp::str->number nil "+123" 0 4)))
  (is (equal -123 (tp::str->number nil "-123" 0 4)))
  (is (equal 123.87 (tp::str->number nil "123.87" 0 6)))
  (is (equal 123.87e10 (tp::str->number nil "123.87e10" 0 9))))

(defun got-field (accum buffer start end)
  (format t "Field: ~A " (subseq buffer start end)))

(defun got-line (accum)
  (format t "End line~&"))
  
(define-csv-parser unix-str-csv :field got-field :line got-line)

(test test-unix-str-csv
  (let ((lines (concatenate 'string "1,2,3,4" '(#\Newline) "5,6,7,8")))
    (unix-str-csv lines nil)))
  
