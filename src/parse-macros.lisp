(in-package :text-parse)

(defmacro get-next-hex ()
  (with-unique-names (next-char)
    `(progn
       (if (getc)
           (let ((,next-char (digit-char-p current 16)))
             (if ,next-char
                 ,next-char
                 (error "looking for hex char, found ~A instead" ,next-char)))
           (error "unexpected eof while looking for next hex char")))))
           

(defmacro hex->char (num-digits)
  `(code-char (+ ,@(loop for i from (1- num-digits) downto 0
                         collecting `(* ,(ash 1 (* i 4)) (get-next-hex))))))

(defmacro putc-until (stops &optional escape mappings)
  (with-unique-names (buffer buffer-start buffer-end)
    `(loop while (and (getc)
                      (case current
                        ,@(stops->cases `,stops)
                        ,(if escape
                             `(,escape (if (getc)
                                           (putc (ecase current ,@mappings))
                                           (error "got eof while looking for escape sequence"))))
                        (otherwise (putc current)))))))

;; TODO: define putc-while for numbers and similar data

;; TODO: need to make this work with multi char sequences and also simplify the definition of which chars are used
(defmacro ignore-while (chars)
  `(loop while (and (getc) (case current
                             (,chars t)
                             (otherwise nil)))))

(defmacro handle-windows-eol ()
  `(progn
     (if (eql (peekc) #\Newline)
         (getc))
     nil))

(defmacro define-string-parser (name &body spec)
  (with-unique-names (in-pos out out-pos)
    (let ((func-name (symbol-name name)))
      `(setf (symbol-function (intern ,func-name))
             (lambda (in-str &optional context)
               (declare (type (simple-array character *) in-str))
               (let ((,in-pos 0)
                     (,out (make-string 1024))
                     (,out-pos 0)
                     (current #\0))
                 (labels ((eof-p ()
                            (= ,in-pos (array-dimension in-str 0)))
                          
                          (getc ()
                            (if (eof-p)
                                nil
                                (progn
                                  (setf current (char in-str ,in-pos))
                                  (incf ,in-pos)
                                  t)))
                          
                          (putc (c)
                            (if (< ,out-pos (array-dimension ,out 0))
                                (progn
                                  (setf (char ,out ,out-pos) c)
                                  (incf ,out-pos))
                                (progn
                                  (setf ,out (grow-string ,out 1024 c))
                                  (incf ,out-pos))))
                          
                          (peekc ()
                            (if (< ,in-pos (array-dimension in-str 0))
                                (char in-str ,in-pos)
                                nil))
                          
                          (contents ()
                            (values ,out 0 ,out-pos))
                          
                          (reset ()
                            (setf ,out-pos 0)))

                   (macrolet ((handle-data-event (to-call)
                                `(multiple-value-bind (buffer start end) (contents)
                                   (setf context (,to-call context buffer start end))
                                   (reset)))
                              (handle-event (to-call)
                                `(setf context (,to-call context))))
                     
                     ,@spec
                     context))))))))
