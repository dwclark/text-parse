(declaim (optimize (debug 3) (safety 3) (speed 0)))

(in-package :text-parse-test)

(in-suite parsers-test)

(defun join-strings (separator list)
  (format nil (concatenate 'string "~{~A~^" separator "~}") list))

(defun accum-line (context event buffer begin end)
  (push (subseq buffer begin end) context))

(defun finish-lines (context event)
  (reverse context))

(define-line-parser lines->list accum-line finish-lines '(#\Newline) #\0)

(test test-line-parser
  (let* ((lines (list "one" "two" "three"))
         (str (join-strings '(#\Newline) lines)))
    (is (equal lines
               (lines->list str nil)))))
