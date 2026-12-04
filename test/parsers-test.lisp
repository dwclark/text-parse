(declaim (optimize (debug 3) (safety 3) (speed 0)))

(in-package :text-parse-test)

(in-suite parsers-test)

(declaim (inline on-line on-end))

(defmacro on-line (context event buffer start end)
  `(1+ ,context))

(defmacro on-end (context event)
  `,context)

(define-line-parser unix-lines-count on-line on-end :context-type fixnum :eol '#.*unix-eol*)
(define-line-parser crlf-lines-count on-line on-end :context-type fixnum :eol '#.*standard-eol*)

(test unix-lines-count
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/lines/largish.txt"))
         (data (uiop:read-file-string path))
         (total-lines (unix-lines-count data 0)))
    (is (= 3000 total-lines))))

(test crlf-lines-count
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/lines/largish-crlf.txt"))
         (data (uiop:read-file-string path))
         (total-lines (crlf-lines-count data 0)))
    (is (= 3000 total-lines))))

(defmacro field-counter (ary event buffer start end)
  `(progn
     (incf (aref ,ary 0))
     ,ary))

(defmacro row-counter (ary event)
  `(progn
     (if (eq :row ,event)
         (incf (aref ,ary 1)))
     ,ary))

(define-csv-parser csv-noop field-counter row-counter :context-type (simple-array fixnum (2)))

(test test-csv-noop-large
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/csv/balance-sheets.csv"))
         (data (uiop:read-file-string path))
         (results (csv-noop data (make-array 2 :element-type 'fixnum :initial-element 0))))
    (is (= 60655 (aref results 0)))
    (is (= 8665 (aref results 1)))))

(declaim (inline csv-buffer csv-no-buffer))

(defun csv-buffer (context event buffer start end)
  (declare (type cons context)
           (type symbol event)
           (type (simple-array character (*)) buffer)
           (type fixnum start end))
  (push (subseq buffer start end) (cdr context))
  context)

(defun csv-no-buffer (context event)
  (declare (type cons context)
           (type symbol event))
  (ecase event
    (:row
     (push (reverse (cdr context)) (car context))
     (setf (cdr context) nil)
     context)
     
    (:eof (reverse (car context)))))

(define-csv-parser csv->lists csv-buffer csv-no-buffer :context-type cons)

(test test-csv->lists
  (let* ((p1 (asdf:system-relative-pathname "text-parse" "test-data/csv/single-entry.csv"))
         (d1 (uiop:read-file-string p1))
         (r1 (csv->lists d1 (cons nil nil)))
         (p2 (asdf:system-relative-pathname "text-parse" "test-data/csv/with-quotes-crlf.csv"))
         (d2 (uiop:read-file-string p2))
         (r2 (csv->lists d2 (cons nil nil)))
         (crlf '(#\Return #\Newline)))
    (is (equalp '(("one") ("two") ("") ("three") ("") ("four")) r1))
    (is (equalp (list (list "field1" "field2" (concatenate 'string "this is" crlf "a multiline" crlf "field"))
                      (list "another field" "" ""))
                r2))))

(define-csv-parser tsv->lists csv-buffer csv-no-buffer :context-type cons :sep-char #\Tab :quote-char #\')

(test test-tsv->lists
  (let* ((p1 (asdf:system-relative-pathname "text-parse" "test-data/csv/weird.tsv"))
         (d1 (uiop:read-file-string p1))
         (r1 (tsv->lists d1 (cons nil nil))))
    (is (equalp (list (list "r1f1" "r1f2" "r1f3")
                      (list "r2f1" "r2f1" "r2f3"))
                r1))))

(defun time-count-fields-rows ()
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/csv/balance-sheets.csv"))
         (data (uiop:read-file-string path))
         (times 10000)
         (total (float (/ (* times 1081453) (* 1024 1024))))
         (the-time (time-it
                    (dotimes (count times)
                      (csv-noop data (make-array 2 :element-type 'fixnum :initial-element 0))))))
    (format t "Total parsed: ~A mb, Total time: ~A secs~%" total (float (/ the-time internal-time-units-per-second)))))

(declaim (inline properties-data properties-no-data))
(defun properties-data (context event buffer begin end)
  (declare (type hash-table context)
           (type (simple-array character (*)) buffer)
           (type fixnum begin end))
  (ecase event
    (:key (setf (gethash :current-key context) (subseq buffer begin end)))
    (:value
     (setf (gethash (gethash :current-key context) context) (subseq buffer begin end))
     (remhash :current-key context)))
  context)

(defun properties-no-data (context event)
  context)

(define-properties-parser standard-properties properties-data properties-no-data :context-type hash-table)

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
         (processed (standard-properties simplest (make-hash-table :test 'equal))))

    (is (length expected) (hash-table-count processed))
    (loop for (e-key . e-value) in expected
          do (is (equal e-value (gethash e-key processed))))))

(test test-sample-wiki
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/properties/sample-wiki.properties"))
         (data (uiop:read-file-string path))
         (processed (standard-properties data (make-hash-table :test 'equal))))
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

(defun time-optimized-speed ()
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/properties/sample-wiki.properties"))
         (data (uiop:read-file-string path))
         (processed (standard-properties data (make-hash-table :test 'equal)))
         (times 100000)
         (total (float (/ (* times 3014) (* 1024 1024))))
         (the-time (time-it
                    (dotimes (count times)
                      (let ((processed (standard-properties data (make-hash-table :test 'equal))))
                        (if (not (= 16 (hash-table-count processed)))
                            (error "not correct parse")))))))
    (format t "Total parsed: ~A MB, total time: ~A secs~%" total (float (/ the-time internal-time-units-per-second)))))


#|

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
