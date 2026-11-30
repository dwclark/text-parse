(in-package :text-parse)

(defun grow-string (str by c)
  (declare (optimize (speed 3) (safety 1) (debug 1))
           (type (simple-array character (*)) str)
           (type fixnum by)
           (type character c))
  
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
  (buffer "" :type (simple-array character (*)))
  (begin 0 :type fixnum)
  (end 0 :type fixnum))

(defun piece-size (p)
  (- (piece-end p) (piece-begin p)))

(defun piece-empty (p)
  (setf (piece-buffer p) ""
        (piece-begin p) 0
        (piece-end p) 0))

(defun piece-empty-p (p)
  (= 0 (array-dimension (piece-buffer p) 0) (piece-begin p) (piece-end p)))
     
(defstruct pieces
  (all nil :type cons)
  (head nil :type cons)
  (current (make-piece) :type piece)
  (computed (make-array 64 :element-type 'character) :type (simple-array character (*)))
  (computed-index 0 :type fixnum))

(defun pieces-new ()
  (let ((current (make-piece))
        (head (cons current nil)))
    (make-pieces :all head :head head :current current)))

(defun pieces-empty (p)
  (let ((head (pieces-head p)))
    (labels ((iter (cell)
               (let ((piece (car cell)))
                 (piece-empty piece)
                 (if (not (eq head cell))
                     (iter (cdr cell))))))
      (iter (pieces-all p))
      (setf (pieces-head p) (pieces-all p)))))

(defun pieces-next (p)
  (if (cdr (pieces-head p))
      (let ((next-cell (cdr (pieces-head p))))
        (setf (pieces-head p) next-cell)
        (setf (pieces-current p) (car next-cell)))
      (let ((new-cell (cons (make-piece) nil)))
        (setf (cdr (pieces-head p)) new-cell)
        (setf (pieces-head p) new-cell)
        (setf (pieces-current p) (car new-cell)))))

(defun pieces-save-existing (p input at)
  (let ((current (pieces-current p)))
    (cond  ((and (eq (piece-buffer current) input)
                 (= (piece-end current) at))
            (incf (piece-end current)))

           ((piece-empty-p current)
            (setf (piece-buffer current) input
                  (piece-begin current) at
                  (piece-end current) (1+ at)))
           (t
            (let ((next (pieces-next p)))
              (setf (piece-buffer next) input
                    (piece-begin next) at
                    (piece-end next) (1+ at)))))))

(defun pieces-save-computed (p the-char)
  (let ((computed (pieces-computed p))
        (index (pieces-index p)))
    (if (/= index (array-dimension computed 0))
        (setf (schar computed index) the-char)
        (setf (pieces-computed p) (grow-string computed (array-dimension computed 0) the-car)))
    (save-existing p computed index)
    (incf (pieces-computed-index p))))

(defun pieces-to-string (p)
  (let ((head (pieces-head p)))
    (labels ((compute-size (cell so-far)
               (if (eq head cell)
                   (+ so-far (piece-size (car cell)))
                   (compute-size (cdr cell) (+ so-far (piece-size (car cell))))))
             (copy-in (cell index buffer)
               (let ((piece (car cell)))
                 (replace buffer (piece-buffer piece)
                          :start1 index :start2 (piece-begin piece) :end2 (piece-end piece))
                 (if (eq head cell)
                     buffer
                     (copy-in (cdr cell) (+ index (piece-size piece)) buffer)))))
      (let ((new-string (make-array (compute-size all 0) :element-type 'character)))
        (copy-in all 0 new-string)))))

(defun pieces-simple-p (p)
  (eq (pieces-all p) (pieces-head p)))

(defun pieces-current-info (pieces)
  (let ((current (pieces-current pieces)))
    (values (piece-buffer current) (piece-begin current) (piece-end current))))
