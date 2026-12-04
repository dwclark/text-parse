(in-package :text-parse)

(defmacro define-parser-function (name context-type &body body)
  (let ((func-name (symbol-name name)))
    `(setf (symbol-function (intern ,func-name))
	       (lambda (input context)
             (declare (optimize (speed 3) (safety 1) (debug 1))
                      (type ,context-type context))
             (block ,name
               (flet ((return-now ()
                        (return-from ,name context)))
                 ,@body
                 context))))))

(defmacro define-parser-output (context eol &body spec)
  (with-unique-names (size buffer pos)
    `(let* ((,buffer (make-array 512 :element-type 'character))
            (,size (array-dimension ,buffer 0))
            (,pos 0))
       (declare (dynamic-extent ,size ,pos))
       (declare (type fixnum ,size ,pos)
                (type (simple-array character (*)) ,buffer))

       (macrolet ((to-buffer (c)
                    `(progn
                       (if (/= ,',pos ,',size)
                           (setf (schar ,',buffer ,',pos) ,c)
                           (progn
                             (setf ,',buffer (grow-string ,',buffer ,',size ,c))
                             (setf ,',size (array-dimension ,',buffer 0))))
                       (incf ,',pos)))

                  (data-in-buffer-p ()
                    `(/= 0 ,',pos))

                  (handle-buffer (function-symbol event-symbol)
                    `(progn
                       (setf ,',context (,function-symbol ,',context ,event-symbol ,',buffer 0 ,',pos))
                       (setf ,',pos 0)))
                  
                  (handle-no-buffer (function-symbol event-symbol)
                    `(setf ,',context (,function-symbol ,',context ,event-symbol)))
                  
                  (parse-region (&body region-body)
                    (parse-region->loop region-body ,eol)))
         ,@spec))))

(defmacro define-parser-string (input &body spec)
  (with-unique-names (pos size)
    `(let ((,pos 0)
           (,size (array-dimension ,input 0)))
       (declare (dynamic-extent ,pos ,size))
       (declare (type fixnum ,pos ,size)
                (type (simple-array character (*)) ,input))
       (symbol-macrolet ((more? (< ,pos ,size))
                         (current (schar ,input ,pos))
                         (next (if (< (1+ ,pos) ,size) (schar ,input (1+ ,pos)) nil)))
         (macrolet ((move () `(incf ,',pos))
                    (pass-n-chars (num function-symbol)
                      `(if (< (+ ,num ,',pos) ,',size)
                           (,function-symbol ,@(loop for i from 0 below `,num
                                                     collecting `(schar ,',input (incf ,',pos))))
                           (error "input too short for ~A characters" ,num))))
           ,@spec)))))
                    
(defmacro define-line-parser (name buffer no-buffer &key (context-type 't) (eol ''(#\Linefeed (#\Return #\Linefeed))))
  `(define-parser-function ,name ,context-type
     (define-parser-string input
       (define-parser-output context ,eol
         (parse-region top-level
                       (:eol (handle-buffer ,buffer :eol) (move))
                       (:eof (if (data-in-buffer-p)
                                 (handle-buffer ,buffer :eol))
                             (handle-no-buffer ,no-buffer :eof))
                       (t (to-buffer loop-current) (move)))))))

(defmacro define-csv-parser (name buffer no-buffer
                             &key (context-type 't) (sep-char #\,) (quote-char #\")
                             (eol ''(#\Linefeed (#\Return #\Linefeed))))
  `(define-parser-function ,name ,context-type
     (define-parser-string input
       (define-parser-output context ,eol
         (let ((pending-data nil))
           (declare (type boolean pending-data))
           (parse-region top-level
                         (,sep-char (setf pending-data t)
                                    (handle-buffer ,buffer :field)
                                    (move))
                         (,quote-char (setf pending-data t)
                                      (move)
                                      (parse-region quoted-level
                                                    (,quote-char (move)
                                                                 (if (char= ,quote-char current)
                                                                     (progn
                                                                       (to-buffer ,quote-char)
                                                                       (move))
                                                                     (return-from quoted-level)))
                                                    (:eof (error "unexpected eof"))
                                                    (t (to-buffer loop-current) (move))))
                         (:eol (setf pending-data nil)
                               (handle-buffer ,buffer :field)
                               (handle-no-buffer ,no-buffer :row)
                               (move))
                         (:eof (if pending-data
                                   (progn
                                     (handle-buffer ,buffer :field)
                                     (handle-no-buffer ,no-buffer :row)))
                               (handle-no-buffer ,no-buffer :eof))
                         (t (setf pending-data t)
                            (to-buffer loop-current)
                            (move))))))))
  
(defmacro define-properties-parser (name buffer no-buffer &key (context-type 't))
  `(define-parser-function ,name ,context-type
     (define-parser-string input
       (define-parser-output context '(#\Linefeed (#\Return #\Linefeed))
         (labels ((skip-key-separator ()
                    (parse-region key-separator
                                  ((#\Space #\Tab #\Form #\= #\:) (move))
                                  (t (return-from key-separator))))
                  
                  (skip-normal-whitespace ()
                    (parse-region normal-whitespace
                                  ((#\Space #\Tab #\Form) (move))
                                  (t (return-from normal-whitespace))))
                  
                  (handle-escaped-eol ()
                    (if (and (char= #\Return current)
                             (char= (next) #\Newline))
                        (move))
                    (move)
                    (skip-normal-whitespace))

                  (handle-escape ()
                    (move)
                    (case current
                      ((#\Newline #\Return) (handle-escaped-eol))
                      (#\u (to-buffer (pass-n-chars 4 4-digit-unicode)) (move))
                      (#\r (to-buffer #\Return) (move))
                      (#\f (to-buffer #\Form) (move))
                      (#\n (to-buffer #\Newline) (move))
                      (#\t (to-buffer #\Tab) (move))
                      (t (to-buffer current) (move)))))

           (declare (inline skip-key-separator skip-normal-whitespace handle-escaped-eol handle-escape))
           
           (parse-region top-level-region
                         ((#\# #\!) (move)
                                    (parse-region comment-region
                                                  (:eof (handle-no-buffer ,no-buffer :eof)
                                                        (return-now))
                                                  (:eol (move)
                                                        (return-from comment-region))
                                                  (t (move))))
                       
                         (t
                          (skip-normal-whitespace)
                          (parse-region key-region
                                        ((#\Space #\: #\=)
                                         (handle-buffer ,buffer :key)
                                         (move)
                                         (skip-key-separator)
                                         (parse-region value-region
                                                       (:eof (handle-buffer ,buffer :value)
                                                             (handle-no-buffer ,no-buffer :eof)
                                                             (return-now))
                                                       
                                                       (:eol (handle-buffer ,buffer :value)
                                                             (move)
                                                             (return-from key-region))
                                                       
                                                       (#\\ (handle-escape))
                                                       
                                                       (t (to-buffer loop-current)
                                                          (move))))
                                        
                                        (#\\ (handle-escape))
                                        
                                        (:eol (if (data-in-buffer-p)
                                                  (progn
                                                    (handle-buffer ,buffer :key)
                                                    (handle-buffer ,buffer :value)))
                                              (move)
                                              (return-from key-region))
                                        
                                        (:eof (if (data-in-buffer-p)
                                                  (progn
                                                    (handle-buffer ,buffer :key)
                                                    (handle-buffer ,buffer :value)))
                                              (handle-no-buffer ,no-buffer :eof)
                                              (return-now))
                                        
                                        (t (to-buffer loop-current) (move))))))))))

