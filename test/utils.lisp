(declaim (optimize (debug 0) (safety 1) (speed 3)))

(in-package :text-parse-test)

(defmacro time-it (&body body)
  (with-unique-names (start)
    `(let ((,start (get-internal-real-time)))
       (declare (type fixnum ,start))
       ,@body
       (- (get-internal-real-time) ,start))))

(defun iterate-chars ()
  (let* ((chars "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ")
         (duplicates 1000)
         (to-test (make-string (* (length chars) duplicates)))
         (counter 0))
    (declare (type fixnum counter))

    (format t "length of to-test ~A~%" (length to-test))
    
    (loop for dup from 0 below duplicates
          do (loop for idx from 0 below (length chars)
                   do (setf (schar to-test (+ (* dup (length chars)) idx)) (schar chars idx))))

    (let ((total (time-it
                  (dotimes (v-ignore 500000)
                    (loop for idx from 0 below (array-dimension to-test 0)
                          do (if (char= (schar to-test idx) #\k)
                                 (incf counter)))))))
      (format t "counter: ~A~%" counter)
      (format t "Total time: ~A secs~%" (float (/ total internal-time-units-per-second))))
    
    ))
    
(defun parse-arrays-initial-indices ()
  (let ((ret (make-array 16 :element-type 'fixnum)))
    (setf (aref ret 0) 0
          (aref ret 1) -1
          (aref ret 2) -1
          (aref ret 3) -1)
    ret))

(declaim (inline parse-arrays-ro-buffer))


(defstruct parse-arrays
  (ro-buffer "" :type (simple-array character (*)))
  (ro-position 0 :type fixnum)
  (comp-buffer (make-array 64 :element-type 'character) :type (simple-array character (*)))
  (comp-position 0 :type fixnum)
  (indices (parse-arrays-initial-indices) :type (simple-array fixnum (*))))

(defun new-parse-arrays (ro-buffer)
  (make-parse-arrays :ro-buffer ro-buffer))

(defun compare-speeds ()
  (labels ((random-char ()
               (code-char (+ 97 (random 26)))))
    (let* ((direct (make-array 2048 :element-type 'character))
           (indirect (new-parse-arrays (make-array 2048 :element-type 'character)))
           (times 1000000)
           (direct-time (time-it
                         (dotimes (count times)
                          (loop for i from 0 below 2048
                                do (setf (aref direct i) (random-char))))))
           (indirect-time (time-it
                           (dotimes (count times)
                             (loop for i from 0 below 2048
                                   do (setf (aref (parse-arrays-ro-buffer indirect) i) (random-char)))))))
      (format t "Total time direct: ~A secs~%" (float (/ direct-time internal-time-units-per-second)))
      (format t "Total time indirect: ~A secs~%" (float (/ indirect-time internal-time-units-per-second))))))
