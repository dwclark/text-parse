(defpackage :text-parse-basic
  (:use #:cl #:alexandria #:fiveam #:text-parse))

(declaim (optimize (debug 3) (safety 3) (speed 0)))

(in-package :text-parse-basic)

#|(defun extract-string (accum buffer start end)
  (subseq buffer start end))

(define-string-parser json-string-parser
  (getc)
  (putc-until ((#\" nil)) #\\ #.*json-escape-mapping*)
  (handle-data-event extract-string))

(define-string-parser single-quoted-string-parser
  (getc)
  (putc-until ((#\' nil)))
  (handle-data-event extract-string))|#

(defun lines->list (event accum &optional buffer start end)
  (case event
    (:eol (push (subseq buffer start end) accum))
    (:eof (reverse accum)))

(define-line-parser unix-line-parser (:eol-sequences #.*unix-eol* :events lines->list :data-events lines->list))

(define-line-parser standard-line-parser (:eol-sequences #.*standard-eol* :events lines->list :data-events lines->list))

(def-suite basic-tests)
(in-suite basic-tests)

#|(test parse-json-string
  (is (string= (concatenate 'string "abcdef" '(#\Newline #\~ #\Form #\Return))
               (json-string-parser "\"abcdef\\n\\u007e\\f\\r\""))))

(test parse-single-quoted-string
  (is (string= "abcdef\\n\\u007e\\f\\r"
               (single-quoted-string-parser "'abcdef\\n\\u007e\\f\\r'"))))|#

(test parse-standard-lines
  (let ((eol '(#\Return #\Newline)))
    (is (equalp (list "ab" "cd" "ef" "gh")
                (standard-line-parser (concatenate 'string "ab" eol "cd" eol "ef" eol "gh") nil)))))

(test parse-unix-lines
  (is (equalp (list "abc" "def")
              (unix-line-parser (concatenate 'string "abc" '(#\Newline) "def") nil))))              

#|(test test-str->number
  (is (equal 123 (tp::str->number nil "123" 0 3)))
  (is (equal 123 (tp::str->number nil "+123" 0 4)))
  (is (equal -123 (tp::str->number nil "-123" 0 4)))
  (is (equal 123.87 (tp::str->number nil "123.87" 0 6)))
  (is (equal 123.87e10 (tp::str->number nil "123.87e10" 0 9))))

(defun got-field (cell buffer start end)
  (push (subseq buffer start end) (cdr cell))
  cell)

(defun got-line (cell)
  (vector-push-extend (reverse (cdr cell)) (car cell))
  (setf (cdr cell) nil)
  cell)

(defun extract-lines (cell)
  (car cell))
  
(define-csv-parser unix-fast-csv :quote-char nil :field got-field :line got-line :finish extract-lines)

(test test-unix-str-csv
  (let* ((lines (concatenate 'string "1,2,3,4" '(#\Newline) "5,6,7,8"))
         (ary (unix-fast-csv lines (cons (make-array 2 :element-type 'list :adjustable t :fill-pointer 0) nil))))
    (is (equalp (vector (list "1" "2" "3" "4") (list "5" "6" "7" "8"))
                ary))))
  
(define-csv-parser windows-csv :line-delimiter #.*standard-eol* :field got-field :line got-line :finish extract-lines)

(test test-windows-str-csv
  (let* ((lines (concatenate 'string "\"1\",\"2\",\"3\"\"\",\"4\"" '(#\Return #\Newline) "\"5\",\"6\",\"7\",\"8\""))
         (ary (windows-csv lines (cons (make-array 2 :element-type 'list :adjustable t :fill-pointer 0) nil))))
    (is (equalp (vector (list "1" "2" "3\"" "4") (list "5" "6" "7" "8"))
                ary))))|#
