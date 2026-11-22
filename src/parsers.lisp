(in-package :text-parse)

(defmacro define-parser-function (name &body body)
  (let ((func-name (symbol-name name)))
    `(setf (symbol-function (intern ,func-name))
	       (lambda (input context)
             ,@body
             context))))

(defmacro define-line-parser (name buffer no-buffer &key (eol ''(#\Linefeed (#\Return :? #\Linefeed))) (sentinel #\0))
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

#|(defmacro key-line-parser (name &key buffer no-buffer (eol ''(#\Linefeed (#\Return :? #\Linefeed))) (sentinel #\0))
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
          (otherwise (putc current) (getc)))))))|#

(defmacro define-csv-parser (name buffer no-buffer eol sentinel
                             &key (sep-char #\,) (quote-char #\"))
  `(define-parser-function ,name
     (define-input-string input ,sentinel
       (define-output-buffer context ,eol ,sentinel
         (let ((needs-row nil))
           (flet ((advance ()
                    (getc)
                    (setf needs-row t))
                  
                  (handle-row ()
                    (handle-buffer ,buffer :field)
                    (handle-no-buffer :row)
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
