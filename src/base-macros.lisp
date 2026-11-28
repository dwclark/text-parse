(in-package :text-parse)

;; simplest solution: define handle-region as macrolet so that can share lexical environment
;; pass characteristics to both define-output-buffer and define-input-buffer, now separate handle region not needed
;; probably should change name of define-output-buffer as it no longer will just define the output buffer

;;need to export putc data-p handle-data-event handle-event
(defmacro define-output-buffer (context-symbol eol sentinel &body spec)
  (with-unique-names (size buffer pos)
    `(let* ((,size 512)
            (,buffer (make-string ,size))
            (,pos 0))
       (declare (dynamic-extent ,size ,pos))
       (declare (type fixnum ,size ,pos)
                (type simple-string ,buffer))
       (flet ((putc (c)
                (if (< ,pos ,size)
                    (setf (schar ,buffer ,pos) c)
                    (setf ,buffer (grow-string ,buffer ,size c)))
                (incf ,pos))
              (data-p ()
                (/= 0 ,pos)))
         (declare (inline putc data-p))
         
         (macrolet ((handle-buffer (function-symbol event-symbol)
                      `(setf ,',context-symbol (,function-symbol ,',context-symbol ,event-symbol ,',buffer 0 (prog1 ,',pos
                                                                                                               (setf ,',pos 0)))))
                    (handle-no-buffer (function-symbol event-symbol)
                      `(setf ,',context-symbol (,function-symbol ,',context-symbol ,event-symbol)))
                    
                    (handle-region (&body region-body)
                      (handle-region->loop region-body ,eol ,sentinel)))
           ,@spec)))))

;;need to export eof-p getc peekc pass-n-chars
(defmacro define-input-string (input sentinel &body spec)
  (with-unique-names (pos size)
    `(let ((,pos 0)
           (,size (array-dimension ,input 0))
           (current ,sentinel))
       (declare (dynamic-extent ,pos ,size current))
       (declare (type fixnum ,pos ,size)
                (type character current)
                (type simple-string ,input))
       (labels ((eof-p () (= ,pos ,size))
                
                (getc ()
                  (if (eof-p)
                      (setf current ,sentinel)
                      (prog1 (setf current (schar ,input ,pos))
                        (incf ,pos))))
       
                (peekc ()
                  (if (not (eof-p))
                      (schar ,input ,pos)
                      ,sentinel)))
         (declare (inline eof-p getc peekc))

         (macrolet ((pass-n-chars (num function-symbol)
                      `(,function-symbol ,@(loop for i from 0 below `,num
                                                 collecting `(if (eof-p)
                                                                 (error "could not find ~A symbols" ,num)
                                                                 (getc))))))
           ,@spec)))))
