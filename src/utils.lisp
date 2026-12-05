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

(defun next-char-after (tree-chars)
  (let ((all (alexandria:flatten tree-chars)))
    (code-char (1+ (char-code (first (sort all #'char>)))))))

(defun multiple-char-match (list-chars)
  `(and (char< loop-current ,(next-char-after list-chars))
        (or ,@(loop for c in list-chars
                    collecting `(char= ,c loop-current)))))

(defun eol-test (e)
  (if (characterp e)
      `(char= ,e loop-current)
      `(and (char= ,(car e) loop-current) (if (char= ,(cadr e) next)
                                         (move)
                                         t))))

(defun eol->cond-clause (eol execute-clauses)
  (if (= 1 (length eol))
      `((char= ,(car eol) loop-current) ,@execute-clauses)
      `((and (char< loop-current ,(next-char-after eol))
             (or ,@(loop for e in eol
                         collecting (eol-test e))))
        ,@execute-clauses)))

(defun clause->cond-clause (clause eol)
  (let ((f-element (car clause)))
    (cond ((characterp f-element)
           `((char= ,f-element loop-current)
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
           do (let ((loop-current current))
                (declare (type character loop-current))
                (cond ,@(mapcar (rcurry #'clause->cond-clause eol) cond-clauses)))
           ,@(extract-eof eof-clause)))))

(defun grow-array (old)
  (declare (optimize (speed 3) (safety 1) (debug 1)))
  (let ((new (make-array (* 2 (array-dimension old 0)) :element-type (array-element-type old))))
    (dotimes (index (array-dimension old 0))
      (setf (aref new index) (aref old index)))
    new))

(declaim (inline 4-digit-unicode))
(defun 4-digit-unicode (c1 c2 c3 c4)
  (declare (type character c1 c2 c3 c4))
  (code-char (+ (* #x1000 (digit-char-p c1 16))
                (* #x100 (digit-char-p c2 16))
                (* #x10 (digit-char-p c3 16))
                (digit-char-p c4 16))))
