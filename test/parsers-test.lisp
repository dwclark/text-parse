(declaim (optimize (debug 3) (safety 3) (speed 0)))

(in-package :text-parse-test)

(in-suite parsers-test)

(defun add-null (s)
  (concatenate 'string s '(#\Nul)))

(defun accum-line (context event buffer begin end)
  (push (subseq buffer begin end) context))

(defun finish-lines (context event)
  (reverse context))

(define-line-parser unix-lines->list accum-line finish-lines :eol '#.*unix-eol*)
(define-line-parser crlf-lines->list accum-line finish-lines :sentinel #.*universal-sentinel*)
(define-line-parser universal->list accum-line finish-lines :eol '#.*universal-newlines* :sentinel #.*universal-sentinel*)

(defparameter *number-lines* (list "one" "two" "three"))
(defparameter *number-lines-nulls* (mapcar #'add-null *number-lines*))
(defparameter *unix-number-lines* (format nil "one~ctwo~cthree" #\Newline #\Newline))
(defparameter *windows-number-lines* (format nil "one~c~ctwo~c~cthree" #\Return #\Newline #\Return #\Newline))
(defparameter *windows-number-lines-nulls* (format nil "one~c~c~ctwo~c~c~cthree~c" #\Nul #\Return #\Newline #\Nul #\Return #\Newline #\Nul))

(defparameter *all* (loop for n from 1 to 11 collecting (format nil "~A" n)))
(defparameter *all-endings*
  (format nil "1~c2~c3~c~c4~c5~c6~c7~c8~c9~c10~c11" '#\Linefeed #\Return #\Return #\Linefeed #\Vt #\Page #\Fs #\Gs #\Rs
          #\Next-Line #\LINE_SEPARATOR #\PARAGRAPH_SEPARATOR))

(test test-unix-line-parser
  (is (equal *number-lines*
             (unix-lines->list *unix-number-lines* nil))))

(test test-windows-line-parser
  (is (equal *number-lines*
             (crlf-lines->list *windows-number-lines* nil)))

  (is (equal *number-lines*
             (crlf-lines->list *unix-number-lines* nil)))

  (is (equal *number-lines-nulls*
             (crlf-lines->list *windows-number-lines-nulls* nil))))

(test test-universal-line-parser
  (is (equal *number-lines*
             (universal->list *windows-number-lines* nil)))

  (is (equal *number-lines*
             (universal->list *unix-number-lines* nil)))

  (is (equal *number-lines-nulls*
             (universal->list *windows-number-lines-nulls* nil)))

  (is (equal *all*
             (universal->list *all-endings* nil))))

