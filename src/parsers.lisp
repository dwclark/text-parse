(in-package :text-parse)

(defmacro define-parser-function (name &body body)
  (let ((func-name (symbol-name name)))
    `(setf (symbol-function (intern ,func-name))
	       (lambda (input context)
             ,@body
             context))))

(defmacro define-line-parser (name buffer no-buffer &key (eol ''(#\Linefeed (#\Return :? #\Linefeed))) (sentinel #\Nul))
  `(define-parser-function ,name
     (define-input-string input ,sentinel
       (define-output-buffer context ,eol ,sentinel
         (getc)
         (handle-region
          (:eol (handle-buffer ,buffer :eol)
                (getc))
          (:eof (if (data-p)
                    (handle-buffer ,buffer :eol))
                (handle-no-buffer ,no-buffer :eof)
                (return))
          (otherwise (putc current) (getc)))))))

(defmacro define-csv-parser (name buffer no-buffer
                             &key (sep-char #\,) (quote-char #\")
                             (eol ''(#\Linefeed (#\Return :? #\Linefeed))) (sentinel #\Nul))
  `(define-parser-function ,name
     (define-input-string input ,sentinel
       (define-output-buffer context ,eol ,sentinel
         (let ((needs-row nil))
           (flet ((advance ()
                    (getc)
                    (setf needs-row t))
                  
                  (handle-row ()
                    (handle-buffer ,buffer :field)
                    (handle-no-buffer ,no-buffer :row)
                    (getc)
                    (setf needs-row nil)))
             (advance)
             (handle-region
              (,sep-char (handle-buffer ,buffer :field)
                         (advance))
              (,quote-char (advance)
                           (handle-region
                            (,quote-char (advance)
                                         (if (char= ,quote-char current)
                                             (progn
                                               (putc ,quote-char)
                                               (advance))
                                             (return)))
                            (:eof (error "unexpected eof"))
                            (otherwise (putc current) (advance))))
              (:eol (handle-row))
              (:eof (handle-row)
                    (handle-no-buffer ,no-buffer :eof)
                    (return))
              (otherwise (putc current) (advance)))))))))

;; Whelp! It looks like sbcl isn't optimizing all of the case statements
;; Although I'm pretty happy with how the code looks, it's not optimizable
(defmacro define-properties-parser (name buffer no-buffer
                                    &key (sentinel #\Nul))
  `(define-parser-function ,name
     (define-input-string input ,sentinel
       (define-output-buffer context '(#\Newline (#\Return :? #\Newline)) ,sentinel
         (labels ((skip-key-separator ()
                    (handle-region
                     ((#\Space #\Tab #\Form #\= #\:) (getc))
                     (otherwise (return))))
                  
                  (skip-normal-whitespace ()
                    (handle-region
                     ((#\Space #\Tab #\Form) (getc))
                     (otherwise (return))))
                  
                  (handle-escaped-eol ()
                    (if (and (char= #\Return current)
                             (char= (peekc) #\Newline))
                        (getc))
                    (getc)
                    (skip-normal-whitespace))

                  (handle-escape ()
                    (getc)
                    (case current
                      (,sentinel nil)
                      ((#\Newline #\Return) (handle-escaped-eol))
                      (#\u (putc (pass-n-chars 4 4-digit-unicode)) (getc))
                      (#\r (putc #\Return) (getc))
                      (#\f (putc #\Form) (getc))
                      (#\n (putc #\Newline) (getc))
                      (#\t (putc #\Tab) (getc))
                      (otherwise (putc current) (getc)))))
                    
           (getc)
           (handle-region top-level-region
                          ((#\# #\!)
                           (handle-region comment-region
                                          (:eof (handle-no-buffer ,no-buffer :eof)
                                                (return-from top-level-region))
                                          (:eol (getc)
                                                (return-from comment-region))
                                          (otherwise (getc))))
                          
                          (otherwise
                           (skip-normal-whitespace)
                           (handle-region key-region
                                          ((#\Space #\: #\=)
                                           (handle-buffer ,buffer :key)
                                           (getc)
                                           (skip-key-separator)
                                           (handle-region value-region
                                                          (:eof (handle-buffer ,buffer :value)
                                                                (handle-no-buffer ,no-buffer :eof)
                                                                (return-from top-level-region))

                                                          (:eol (handle-buffer ,buffer :value)
                                                                (getc)
                                                                (return-from key-region))

                                                          (#\\ (handle-escape))

                                                          (otherwise (putc current)
                                                                     (getc))))

                                          (#\\ (handle-escape))

                                          (:eol (if (data-p)
                                                    (progn
                                                      (handle-buffer ,buffer :key)
                                                      (handle-buffer ,buffer :value)))
                                                (getc)
                                                (return-from key-region))

                                          (:eof (if (data-p)
                                                    (progn
                                                      (handle-buffer ,buffer :key)
                                                      (handle-buffer ,buffer :value)))
                                                (handle-no-buffer ,no-buffer :eof)
                                                (return-from top-level-region))

                                          (otherwise (putc current) (getc)))))
           context)))))

(defun simple-line-counter (input)
  (declare (optimize (speed 3) (safety 1) (debug 1))
           (type simple-string input))
  (loop with size of-type fixnum = (array-dimension input 0)
        with num-lines of-type fixnum = 0
        with i of-type fixnum = 0
        while (< i size)
        do (if (char= #\Newline (schar input i))
               (incf num-lines))
           (incf i)
        finally (return num-lines)))
