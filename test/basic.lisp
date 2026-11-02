(defpackage :text-parse-basic
  (:use #:cl #:alexandria #:fiveam #:text-parse))

(declaim (optimize (debug 3) (safety 3) (speed 0)))

(in-package :text-parse-basic)

(define-string-parser json-string-parser
  (getc)
  (putc-until ((#\" nil)) subseq #\\ #.*json-escape-mapping*))

(define-string-parser single-quoted-string-parser
  (getc)
  (putc-until ((#\' nil)) subseq nil nil))

(define-string-parser unix-ld-parser
  (let ((accum nil))
    (loop while (not (eof-p))
          do (push (putc-until #.*unix-eol* subseq) accum)
             (reset)
          finally (return (reverse accum)))))

(define-string-parser standard-ld-parser
  (let ((accum nil))
    (loop while (not (eof-p))
          do (push (putc-until #.*standard-eol* subseq) accum)
             (reset)
          finally (return (reverse accum)))))

(def-suite basic-tests)
(in-suite basic-tests)

(test parse-json-string
  (is (string= (concatenate 'string "abcdef" '(#\Newline #\~ #\Form #\Return))
               (json-string-parser "\"abcdef\\n\\u007e\\f\\r\""))))

(test parse-single-quoted-string
  (is (string= "abcdef\\n\\u007e\\f\\r"
               (single-quoted-string-parser "'abcdef\\n\\u007e\\f\\r'"))))

(test parse-unix-lines
  (is (equalp (list "abc" "def")
              (unix-ld-parser (concatenate 'string "abc" '(#\Newline) "def")))))

(test parse-standard-lines
  (let ((eol '(#\Return #\Newline)))
    (is (equalp (list "ab" "cd" "ef" "gh")
                (standard-ld-parser (concatenate 'string "ab" eol "cd" eol "ef" eol "gh"))))))
              
