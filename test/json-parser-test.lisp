(declaim (optimize (debug 3) (safety 3) (speed 0)))

(in-package :text-parse-test)

(in-suite parsers-test)

(defun single-data-buffer (context event buffer start end)
  (ecase event
    (:string (subseq buffer start end))
    (:integer (parse-integer buffer :start start :end end))
    (:float (let ((*read-default-float-format* 'double-float))
              (read-from-string buffer :start start :end end)))
    ((:null :true :false) event)))

(defun single-data-no-buffer (context event)
  event)

(define-json-parser single-data-json single-data-buffer single-data-no-buffer)

(test test-single-data-json
  (is (eq :false (single-data-json "false" nil)))
  (is (eq :true (single-data-json "true" nil)))
  (is (eq :null (single-data-json "null" nil)))
  (is (= 1234 (single-data-json "1234" nil)))
  (is (string= "abcd" (single-data-json "\"abcd\"" nil)))
  )
