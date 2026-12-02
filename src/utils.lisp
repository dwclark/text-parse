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

(defun grow-array (old)
  (declare (optimize (speed 3) (safety 1) (debug 1)))
  (let ((new (make-array (* 2 (array-dimension old 0)) :element-type (array-element-type old))))
    (dotimes (index (array-dimension old 0))
      (setf (aref new index) (aref old index)))
    new))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +count-index+ 0)
  (defconstant +start-base-index+ 1)
  (defconstant +unassigned-id+ 0)
  (defconstant +ro-id+ 1)
  (defconstant +comp-id+ 2)
  (defconstant +start-index+ 1)
  (defconstant +end-index+ 2))

(defun pa-make-indices ()
  (make-array 16 :element-type 'fixnum :initial-element 0))

(defmacro pa-count (indices)
  `(aref ,indices 0))

(defmacro pa-simple-p (indices)
  `(= 1 (aref ,indices 0)))

(defmacro pa-base-index (num)
  `(+ 1 (* ,num 3)))

(defmacro pa-reset (indices)
  `(fill ,indices 0))

(defmacro pa-update-triple (indices base index-type pos)
  `(progn
     (setf (aref ,indices ,base) ,index-type
           (aref ,indices (+ #.+start-index+ ,base)) ,pos
           (aref ,indices (+ #.+end-index+ ,base)) (1+ ,pos))
     (incf (aref ,indices #.+count-index+))
     ,base))

(defmacro pa-update-indices (indices base-index buffer-type buffer-position)
  (if (not (symbolp indices))
      (error "indices must be a symbol"))
  (if (not (symbolp base-index))
      (error "base-index must be a symbol"))
  (if (not (integerp buffer-type))
      (error "buffer-type must be and integer"))
  
  (with-unique-names (id type pos new-base)
    `(let ((,id (aref ,indices ,base-index))
           (,pos ,buffer-position))
       (cond ((and (= ,id ,buffer-type) (= (aref ,indices (+ #.+end-index+ ,base-index)) ,pos))
              (incf (aref ,indices (+ #.+end-index+ ,base-index))))
             
             ((= ,id #.+unassigned-id+)
              (pa-update-triple ,indices ,base-index ,buffer-type ,pos))

             (t
              (let ((,new-base (+ 3 ,base-index)))
                (if (not (< (+ #.+end-index+ ,new-base) (array-dimension ,indices 0)))
                    (setf ,indices (grow-array ,indices)))
                (setf ,base-index ,new-base)
                (pa-update-triple ,indices ,new-base ,buffer-type ,pos)))))))

(defun pa-buffer (ro comp indices num)
  (declare (type (simple-array fixnum (*)) indices)
           (type fixnum num))
  (let* ((base-index (pa-base-index num))
         (id (aref indices base-index))
         (buffer (cond ((= #.+ro-id+ id) ro)
                       ((= #.+comp-id+ id) comp)
                       (t (error "bad pa index, was ~A" id))))
         (start (aref indices (+ #.+start-index+ base-index)))
         (end (aref indices (+ #.+end-index+ base-index))))
    (values buffer start end)))

(defun pa-character-count (indices)
  (declare (type (simple-array fixnum (*)) indices))
  (loop for i from 0 below (pa-count indices)
        summing (let ((base (pa-base-index i)))
                  (- (aref indices (+ base #.+end-index+)) (aref indices (+ base #.+start-index+))))))

(defun pa-to-string (ro comp indices)
  (let ((new (make-array (pa-character-count indices) :element-type 'character)))
    (loop with target-index = 0
          for i from 0 below (pa-count indices)
          do (multiple-value-bind (buffer start end) (pa-buffer ro comp indices i)
               (replace new buffer :start1 target-index :start2 start :end2 end)
               (incf target-index (- end start))))
    new))
