(declaim (optimize (debug 3) (safety 3) (speed 0)))

(in-package :text-parse-test)

(in-suite parsers-test)

(declaim (inline on-line on-end))

(defmacro on-line (context event buffer start end)
  `(1+ ,context))

(defmacro on-end (context event)
  `,context)

(define-line-parser unix-lines on-line on-end :context-type fixnum :eol '(#\Newline))

(defun time-count-lines ()
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/lines/largish.txt"))
         (data (uiop:read-file-string path))
         (times 100000)
         (total (float (/ (* times 159000) (* 1024 1024))))
         (total-lines 0)
         (the-time (time-it
                    (dotimes (count times)
                      (incf total-lines (unix-lines data 0))))))
    (format t "Total parsed: ~A, Total time: ~A secs~%" total (float (/ the-time internal-time-units-per-second)))))

#|(defun add-null (s)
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

(defun csv-data (context event buffer begin end)
  (let ((cols (cdr context)))
    (vector-push-extend (subseq buffer begin end) cols))
  context)

(defun csv-no-data (context event)
  (let ((rows (car context))
        (cols (cdr context)))
    (ecase event
      (:row
       (vector-push-extend cols rows)
       (setf (cdr context) (make-array 0 :element-type 'string :adjustable t :fill-pointer 0)))
      (:eof nil))
    context))

(defun make-csv-context ()
  (cons (make-array 0 :adjustable t :fill-pointer 0)
        (make-array 0 :element-type 'string :adjustable t :fill-pointer 0)))

(define-csv-parser standard-csv csv-data csv-no-data)
(define-csv-parser weird-csv csv-data csv-no-data :sep-char #\~ :quote-char #\')

(test test-standard-csv
  (let* ((data "1,2,3
4,5,6
7,8,9")
         (quoted-data "\"1\",\"2\",\"3\"
\"4\",\"5\",\"6\"
\"7\",\"8\",\"9\"")
         (lots-of-quotes "\"on\"\"e\",\"tw\"\"o\",\"thre\"\"e\""))
         
    
    (is (equalp (vector (vector "1" "2" "3") (vector "4" "5" "6") (vector "7" "8" "9"))
                (car (standard-csv data (make-csv-context)))))
    (is (equalp (vector (vector "1" "2" "3") (vector "4" "5" "6") (vector "7" "8" "9"))
                (car (standard-csv quoted-data (make-csv-context)))))
    (is (equalp (vector (vector "on\"e" "tw\"o" "thre\"e"))
                (car (standard-csv lots-of-quotes (make-csv-context)))))
    ))

(test test-weird-csv
  (let* ((data "1~2~3
'4'~'5'~'6'"))
    (is (equalp (vector (vector "1" "2" "3") (vector "4" "5" "6"))
                (car (weird-csv data (make-csv-context)))))))

(defun make-properties-context ()
  (cons (make-hash-table :test 'equal) ""))
  
(defun properties-data (context event buffer begin end)
  (let ((hash-table (car context)))
    (ecase event
      (:key (setf (cdr context) (subseq buffer begin end)))
      (:value
       (setf (gethash (cdr context) hash-table) (subseq buffer begin end))
       (setf (cdr context) ""))))
  context)

(defun properties-no-data (context event)
  (ecase event
    (:eol context)
    (:eof (car context))))
       
(define-properties-parser standard-properties properties-data properties-no-data)

(test test-simplest-properties
  (let* ((simplest "foo1=bar1

foo2 bar2
       
foo3:bar3
foo4 :=    bar4
foo\\t\\n\\u004b:bar\\b
foo5:    Happy \\
         Birthday!
helloInJapanese = こんにちは")
                   
         (expected (list (cons "foo1" "bar1")
                         (cons "foo2" "bar2")
                         (cons "foo3" "bar3")
                         (cons "foo4" "bar4")
                         (cons (format nil "foo~c~c~c" #\Tab #\Newline #\K) (format nil "barb"))
                         (cons "foo5" "Happy Birthday!")
                         (cons "helloInJapanese" "こんにちは")))
         (processed (standard-properties simplest (make-properties-context))))
                                        

    (is (length expected) (hash-table-size processed))
    (loop for (e-key . e-value) in expected
          do (is (equal e-value (gethash e-key processed))))))

(test test-sample-wiki
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/properties/sample-wiki.properties"))
         (data (uiop:read-file-string path))
         (processed (standard-properties data (make-properties-context))))
    (is (= 16 (hash-table-count processed)))
    (is (equal "https://en.wikipedia.org/" (gethash "website" processed)))
    (is (equal "English" (gethash "language" processed)))
    (is (equal "" (gethash "empty" processed)))
    (is (equal ".properties files" (gethash "topic" processed)))
    (is (equal "hello" (gethash "hello" processed)))
    (is (equal ".properties files" (gethash "topic" processed)))
    (is (equal " <-This space is not ignored." (gethash "whitespaceStart" processed)))
    (is (equal "second" (gethash "duplicateKey" processed)))
    (is (equal "This is the value for the key \"delimiterCharacters:= \"" (gethash "delimiterCharacters:= " processed)))
    (is (equal "This line continues" (gethash "multiline" processed)))
    (is (equal "c:\\wiki\\templates" (gethash "path" processed)))
    (is (equal "This is line one and\\# This is line two" (gethash "oddKey" processed)))
    (is (equal "Welcome to Wikipedia!" (gethash "welcome" processed)))
    (is (equal (format nil "This is a newline~c and a carriage return~c and a tab~c." #\Newline #\Return #\Tab)
               (gethash "valueWithEscapes" processed)))
    (is (equal "こんにちは" (gethash "helloInJapanese" processed)))
    (is (equal "こんにちは" (gethash "encodedHelloInJapanese" processed)))))


(declaim (optimize (debug 0) (safety 1) (speed 3))
         (inline optimized-data optimized-no-data no-op-data no-op-no-data))

(defun optimized-data (context event buffer begin end)
  (declare (type cons context)
           (type symbol event)
           (type simple-string buffer)
           (type fixnum begin end))
  (let ((table (car context)))
    (declare (type table hash-table))
    (ecase event
      (:key (setf (cdr context) (subseq buffer begin end)))
      (:value
       (setf (gethash (cdr context) table) (subseq buffer begin end))
       (setf (cdr context) ""))))
  context)

(defun optimized-no-data (context event)
  (declare (type cons context)
           (type symbol event))
  
  (ecase event
    (:eol context)
    (:eof (car context))))

(define-properties-parser optimized-properties optimized-data optimized-no-data)

(defun time-optimized-speed ()
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/properties/mostly-comments.properties"))
         (data (uiop:read-file-string path))
         (processed (optimized-properties data (make-properties-context)))
         (times 100000)
         (total (float (/ (* times 117987) (* 1024 1024))))
         (the-time (time-it
                    (dotimes (count times)
                      (let ((processed (optimized-properties data (make-properties-context))))
                        (if (not (= 1 (hash-table-count processed)))
                            (error "not correct parse")))))))
    (format t "Total parsed: ~A MB, total time: ~A secs~%" total (float (/ the-time internal-time-units-per-second)))))


(defun no-op-data (context event buffer begin end) context)
(defun no-op-no-data (context event) context)
(define-properties-parser no-op-properties no-op-data no-op-no-data)

(defun time-no-op-speed ()
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/properties/sample-wiki.properties"))
         (data (uiop:read-file-string path))
         (times 100000)
         (total (float (/ (* times 3014) (* 1024 1024))))
         (the-time (time-it
                    (dotimes (count times)
                      (no-op-properties data nil)))))
    (format t "Total parsed: ~A, Total time: ~A secs~%" total (float (/ the-time internal-time-units-per-second)))))

(declaim (inline line-char-count extract-count))

(defun line-char-count (context event buffer begin end)
  (declare (type fixnum context begin end))
  (incf context (the fixnum (- end begin))))

(defun extract-count (context event)
  (declare (type fixnum context))
  context)

(define-line-parser count-chars line-char-count extract-count :eol '#.*unix-eol*)

(defun time-count-chars ()
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/lines/largish.txt"))
         (data (uiop:read-file-string path))
         (times 100000)
         (total (float (/ (* times 159000) (* 1024 1024))))
         (total-chars 0)
         (the-time (time-it
                    (dotimes (count times)
                      (incf total-chars (tp::simple-line-counter data))))))
    (format t "Total parsed: ~A, Total time: ~A secs~%" total (float (/ the-time internal-time-units-per-second)))))
|#
