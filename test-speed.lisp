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
  (let ((direct (make-array 2048 :element-type 'character))
        (indirect (new-parse-arrays (make-array 2048 :element-type 'character)))
        (times 100))
    (labels ((random-char ()
               (code-char (+ 97 (random 26)))))
      (dotimes (count times)
        (
