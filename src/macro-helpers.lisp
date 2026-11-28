(in-package :text-parse)

(declaim (inline 4-digit-unicode))
(defun 4-digit-unicode (c1 c2 c3 c4)
  (declare (type character c1 c2 c3 c4))
  (code-char (+ (* #x1000 (digit-char-p c1 16))
                (* #x100 (digit-char-p c2 16))
                (* #x10 (digit-char-p c3 16))
                (digit-char-p c4 16))))

(defun grow-string (str by c)
  (let* ((size (array-dimension str 0))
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
  (cond ((or (characterp key) (consp key))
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
  (if (symbolp (first body-list))
      `(loop named ,(first body-list)
             do (case current
                  ,@(translate-cases (rest body-list) eol sentinel)))    
      `(loop do (case current
                  ,@(translate-cases body-list eol sentinel)))))
