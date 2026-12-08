(declaim (optimize (debug 3) (safety 3) (speed 0)))

(in-package :text-parse-test)

(in-suite parsers-test)

(defun single-data-buffer (context event buffer start end)
  (declare (ignore context))
  (ecase event
    (:string (subseq buffer start end))
    (:integer (parse-integer buffer :start start :end end))
    (:float (let ((*read-default-float-format* 'double-float))
              (read-from-string buffer nil nil :start start :end end)))))

(defun single-data-no-buffer (context event)
  (declare (ignore context))
  (if (eq :eof event) context event))

(define-json-parser single-data-json single-data-buffer single-data-no-buffer)

(test test-single-data-json
  (is (eq :false (single-data-json "false" nil)))
  (is (eq :true (single-data-json "true" nil)))
  (is (eq :null (single-data-json "null" nil)))
  (is (= 1234 (single-data-json "1234" nil)))
  (is (string= "abcd" (single-data-json "\"abcd\"" nil)))
  (is (string= "abcd" (single-data-json "\"\\u0061b\\u0063d\"" nil))))

(declaim (optimize (speed 3) (safety 1) (debug 1)))
(declaim (inline handle-new-data vec-map-buffer vec-map-no-buffer))

(defun handle-new-data (stack event data)
  (declare (type list stack)
           (type symbol event))
  
  (let ((top (first stack)))
    (etypecase top
      (hash-table (if (eq :key event)
                      (setf (gethash :current-key top) data)
                      (let ((key (gethash :current-key top)))
                        (remhash :current-key top)
                        (setf (gethash key top) data))))
      (array (vector-push-extend data top))
      (null (push data stack)))

    stack))

(defun vec-map-buffer (stack event buffer start end)
  (declare (type list stack)
           (type symbol event)
           (type (simple-array character (*)) buffer)
           (type fixnum start end))
  
  (handle-new-data stack event
                   (ecase event
                     ((:key :string) (subseq buffer start end))
                     (:integer (parse-integer buffer :start start :end end))
                     (:float (let ((*read-default-float-format* 'double-float))
                               (read-from-string buffer nil nil :start start :end end))))))
        
(defun vec-map-no-buffer (stack event)
  (declare (type list stack)
           (type symbol event))
  
  (ecase event
    (:start-object (let* ((new (make-hash-table :test 'equal))
                          (stack (handle-new-data stack event new)))
                     (if (not (eq (car stack) new))
                         (push new stack))
                     stack))
    
    (:start-array (let* ((new (make-array 0 :adjustable t :fill-pointer 0))
                         (stack (handle-new-data stack event new)))
                    (if (not (eq (car stack) new))
                        (push new stack))
                    stack))
    
    ((:null :true :false) (handle-new-data stack event event))
    
    ((:end-object :end-array)
     (if (cadr stack)
         (progn (pop stack)
                stack)
         stack))
    
    (:eof stack)))

(define-json-parser vec-map-json vec-map-buffer vec-map-no-buffer :context-type list :finalizer car)

(test test-multiple-data-json
  (let ((one "[1,2,3]")
        (two "[1,2,[3,4,5]]")
        (three "{ \"one\": true, \"two\": [1,2,3] }")
        (four "[ { \"one\": 1 }, { \"two\": 2 } ]"))

    (is (equalp (vector 1 2 3) (vec-map-json one nil)))
    (is (equalp (vector 1 2 (vector 3 4 5)) (vec-map-json two nil)))
    (is (equalp (alist-hash-table (list (cons "one" :true) (cons "two" (vector 1 2 3))) :test 'equal)
                (vec-map-json three nil)))
    (is (equalp (vector (alist-hash-table (list (cons "one" 1)) :test 'equal)
                        (alist-hash-table (list (cons "two" 2)) :test 'equal))
                (vec-map-json four nil)))
    ))

(test test-simple-all-types-json
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/json/simple-all-types.json"))
         (data (uiop:read-file-string path))
         (json (vec-map-json data nil)))
    (is (equalp (alist-hash-table (list (cons "testRunId" "run-2026-11-30-001")
                                        (cons "status"  "passed")
                                        (cons "durationMs" 142)
                                        (cons "environment" (alist-hash-table (list (cons "name" "staging")
                                                                                    (cons "region" "us-west-2")) :test 'equal))
                                        (cons "users" (vector (alist-hash-table (list (cons "id" 101)
                                                                                      (cons "username" "alex_tester")
                                                                                      (cons "email" "alex@example.com")
                                                                                      (cons "active" :true)
                                                                                      (cons "roles"  (vector "admin" "qa"))) :test 'equal)
                                                              (alist-hash-table (list (cons "id" 102)
                                                                                      (cons "username" "sam_dev")
                                                                                      (cons "email" "sam@example.com")
                                                                                      (cons "active" :false)
                                                                                      (cons "roles" (vector "viewer"))) :test 'equal)))
                                        (cons "metadata" (alist-hash-table (list (cons "tags" (vector "smoke-test" "json-v1"))
                                                                                 (cons "notes" :null)) :test 'equal))) :test 'equal)
                (vec-map-json data nil)))))

(test test-64Kb-file
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/json/64KB.json"))
         (data (uiop:read-file-string path))
         (json (vec-map-json data nil)))
    (is (= 197 (length json)))
    (is (every #'(lambda (h)
                   (= 5 (hash-table-count h)))
               json))))

(defun time-vec-map-json ()
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/json/64KB.json"))
         (data (uiop:read-file-string path))
         (processed (vec-map-json data nil))
         (times 100000)
         (total (float (/ (* times 63790) (* 1024 1024))))
         (the-time (time-it
                    (dotimes (count times)
                      (let ((processed (vec-map-json data nil)))
                        (if (not (= (length processed)))
                            (error "not correct parse")))))))
    (format t "Total parsed: ~A MB, total time: ~A secs, ~A MB/s~%"
            total
            (float (/ the-time internal-time-units-per-second))
            (/ total (/ the-time internal-time-units-per-second)))))


(define-json-parser no-op-json no-op no-op)

(defun time-no-op-json ()
  (let* ((path (asdf:system-relative-pathname "text-parse" "test-data/json/64KB.json"))
         (data (uiop:read-file-string path))
         (times 100000)
         (total (float (/ (* times 63790) (* 1024 1024))))
         (the-time (time-it
                    (dotimes (count times)
                      (no-op-json data nil)))))

    (format t "Total parsed: ~A MB, total time: ~A secs, ~A MB/s~%"
            total
            (float (/ the-time internal-time-units-per-second))
            (/ total (/ the-time internal-time-units-per-second)))))
