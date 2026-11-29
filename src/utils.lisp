(in-package :text-parse)

(defun grow-string (str by c)
  (let* ((size (array-dimension str 0))
         (new-string (make-array (+ size by) :element-type 'character)))
    (loop for i from 0 below size
          do (setf (char new-string i) (char str i))
          finally (setf (char new-string size) c))
    new-string))

(defun multiple-char-match (list-chars)
  `(or ,@(loop for c in list-chars
               collecting `(char= ,c current))))

(defun eol-test (e)
  (if (characterp e)
      `(char= ,e current)
      `(and (char= ,(car e) current) (if (char= ,(cadr e) next)
                                         (move)
                                         t))))

(defun eol->cond-clause (eol execute-clauses)
  (if (= 1 (length eol))
      `((char= ,(car eol) current) ,@execute-clauses)
      `((or ,@(loop for e in eol
                    collecting (eol-test e)))
        ,@execute-clauses)))

(defun clause->cond-clause (clause eol)
  (let ((f-element (car clause)))
    (cond ((characterp f-element)
           `((char= ,f-element current)
             ,@(rest clause)))
          
          ((and (consp f-element) (characterp (car f-element)))
           `(,(multiple-char-match f-element)
             ,@(rest clause)))

          ((and (symbolp f-element) (eq 't f-element))
           `(t ,@(rest clause)))

          ((and (symbolp f-element) (eq :eol f-element))
           (eol->cond-clause eol (rest clause))))))

(defun extract-eof (clauses)
  (if clauses
      `(finally (if (not more?) (progn ,@(cdar clauses) (return-now))))
      nil))

(defun parse-region->loop (body-list eol)
  (flet ((eof-p (c)
           (eq (car c) :eof)))
    (let* ((the-name (if (symbolp (car body-list)) (car body-list) nil))
           (the-body (if the-name (cdr body-list) body-list))
           (cond-clauses (remove-if #'eof-p the-body))
           (eof-clause (remove-if-not #'eof-p the-body)))
      
    `(loop ,@(if the-name `(named ,the-name) nil)
           while more?
           do (cond ,@(mapcar (rcurry #'clause->cond-clause eol) cond-clauses))
           ,@(extract-eof eof-clause)))))

(defstruct piece
  (buffer "" :type (simple-array character(*)))
  (begin 0 :type fixnum)
  (end 0 :type fixnum))

(defstruct pieces
  (buffers (make-array 4 :element-type 'piece :adjustable t :fill-pointer 0) :type (vector piece *))
  (current (make-piece) :type piece)
  (computed (make-array 64 :element-type 'character) :type (simple-array character (*)))
  (computed-index 0 :type fixnum))

(defun pieces-save-existing (p input at)
  (let ((current (pieces-current p)))
    (if (and (eq (piece-buffer current) input)
             (= (piece-end current) at))
        (incf (piece-end current))
        (let ((new (make-piece :buffer input :begin at :end (1+ at))))
          (setf (pieces-current p) new)
          (vector-push-extend new (pieces-buffers p))))))

(defun pieces-save-computed (p the-char)
  (let ((computed (pieces-computed p))
        (index (pieces-index p)))
    (setf (schar computed index) the-char)
    (save-existing p computed index)
    (incf (pieces-computed-index p))))

(defun pieces-to-string (pieces)
  (let* ((total-size (loop for piece across pieces
                           summing (- (piece-end piece) (piece-begin))))
         (str (make-array total-size :element-type 'character)))
    (loop with index = 0
          for piece across pieces
          do (replace str (piece-buffer piece) :start1 index :start2 (piece-begin piece) :end2 (piece-end piece))
             (incf index (- (piece-end piece) (piece-begin piece)))
          finally (return str))))

(defun pieces-simple-p (pieces)
  (= 1 (fill-pointer (pieces-buffers pieces))))

(defun pieces-has-p (pieces)
  (/= 0 (fill-pointer (pieces-buffers pieces))))

(defun pieces-current-info (pieces)
  (let ((current (pieces-current pieces)))
    (values (piece-buffer current) (piece-begin current) (piece-end current))))
       
    

           
