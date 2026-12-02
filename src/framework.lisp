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
                                                     collecting `(schar ,',input (+ ,num ,',pos))))
                           (error "input too short for ~A characters" ,num))))
           ,@spec)))))
                    
(defmacro define-line-parser (name buffer no-buffer &key (context-type 't) (eol ''(#\Linefeed (#\Return #\Linefeed))))
  `(define-parser-function ,name ,context-type
     (define-parser-string input
       (define-parser-output context ,eol
         (parse-region top-level
                       (:eol (handle-buffer ,buffer :eol) (move))
                       (:eof (handle-no-buffer ,no-buffer :eof))
                       (t (to-buffer loop-current) (move)))))))

