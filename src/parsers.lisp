(in-package :text-parse)

(defmacro empty-handler (context &optional buffer start end)
  'nil)

(defmacro define-line-parser (name &key markers (eol 'empty-handler) (finish 'empty-handler))
  `(define-string-parser ,name
     (loop while (not (eof-p))
           do (putc-until ,markers)
              (handle-data-event ,eol)
           finally (handle-event ,finish))))

;; TODO: fix this to supply a unique name for flushed-line
(defmacro define-csv-parser (name &key (field-delimiter #\,) (quote-char #\")
                                  (line-delimiter '#.*unix-eol*) (field 'empty-handler)
                                  (line 'empty-handler) (finish 'empty-handler))
  `(define-string-parser ,name
     (loop with flushed-line = t
           while (not (eof-p))
           do (getc)
              (setf flushed-line nil)
              (case current
                (,field-delimiter
                 (handle-data-event ,field))

                ,@(stops->cases `,line-delimiter `(progn (handle-data-event ,field) (handle-event ,line) (setf flushed-line t)))
                
                ,(if quote-char
                     `(,quote-char (loop while (and (not (eof-p)) (getc))
                                         do (case current
                                              (,quote-char (if (eql ,quote-char (peekc))
                                                               (progn
                                                                 (getc)
                                                                 (putc ,quote-char))
                                                               (return)))
                                              (otherwise (putc current))))))
                (otherwise (putc current)))
           finally (if (not flushed-line)
                       (progn
                         (handle-data-event ,field)
                         (handle-event ,line))))))
              
                 
