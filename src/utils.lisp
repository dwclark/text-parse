(in-package :text-parse)

(defun grow-string (str by c)
  (let ((size (array-dimension str 0))
        (new-string (make-string (+ size by))))
    (loop for i from 0 below size
          do (setf (char new-string i) (char str i))
          finally (setf (char new-string size) c))
    new-string))

(defun str->number (accum buffer start end)
  ;; (loop with accum = 0
  ;;       with first = 1
  ;;       with last = (1- end)
  ;;       with tens = 1
  ;;       for i from last downto start
  ;;       do (setf accum (let ((d (digit-char-p (char buffer i))))
  ;;                        (if (not d)
  ;;                            (return)
  ;;                            (prog1 (+ accum (* tens d))
  ;;                              (setf tens (* 10 tens))))))
  ;;       finally (return-from str->number accum))

  (read-from-string buffer nil nil :start start :end end))

(defun stops->cases (stops &optional ret)
  (loop for stop in stops
        collecting (if (characterp stop)
                       `(,stop ,(if ret ret nil))
                       `(,(car stop) (loop for consumed in ',(cdr stop)
                                           do (if (eql (peekc) consumed)
                                                  (getc))
                                           finally (return ,(if ret ret nil)))))))
                                               
                             
