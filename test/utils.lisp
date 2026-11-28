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
    
