(in-package :text-parse)

(defun grow-string (str by c)
  (let ((size (array-dimension str 0))
        (new-string (make-string (+ size by))))
    (loop for i from 0 below size
          do (setf (char new-string i) (char str i))
          finally (setf (char new-string size) c))
    new-string))
  
