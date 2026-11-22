(in-package :text-parse)

(defun grow-string (str by c)
  (let ((size (array-dimension str 0))
        (new-string (make-string (+ size by))))
    (loop for i from 0 below size
          do (setf (char new-string i) (char str i))
          finally (setf (char new-string size) c))
    new-string))

(defun rest-eol (eol actions)
  (cond ((null eol)
         actions)

        ((eq :? (car eol))
         `((if (char= ,(cadr eol) (peekc))
               (progn
                 (getc)
                 ,@(rest-eol (cddr eol) actions))
               (progn
                 ,@actions))))

        (t
         `((if (char= ,(car eol))
               (progn
                 ,@(rest-eol (rest eol) actions))
               (error "unhandled case in handle-region ~A" ,(car eol)))))))
              

(defun translate-case (key actions eol sentinel)
  (cond ((characterp key)
         `((,key ,@actions)))

        ((and (symbolp key) (eq :eof key))
         `((,sentinel ,@actions)))

        ((and (symbolp key) (eq 'otherwise key))
         `((otherwise ,@actions)))

        (t
         (loop for eol-case in eol
               collecting (if (characterp eol-case)
                              `(,eol-case ,@actions)
                              `(,(car eol-case) ,@(rest-eol (rest eol-case) actions)))))))

(defun translate-cases (body-list eol sentinel)
  (loop for (key . actions) in body-list
        appending (translate-case key actions eol sentinel)))

(defun handle-region->loop (body-list eol sentinel)
  `(loop do (case current
              ,@(translate-cases body-list eol sentinel))))
