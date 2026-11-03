(in-package :text-parse)

(defmacro empty-handler (context &optional buffer start end)
  'nil)

(defmacro define-line-parser (name &key markers (eol 'empty-handler) (finish 'empty-handler))
  `(define-string-parser ,name
     (loop while (not (eof-p))
           do (putc-until ,markers)
              (handle-data-event ,eol)
           finally (handle-event ,finish))))

(defmacro define-csv-parser (name &key (field-delimiter #\,) (quote-char #\")
                                    (line-delimiter '#.*unix-eol*) (field 'empty-handler)
                                    (line 'empty-handler) (finish 'empty-handler))
  (with-unique-names (last-event)
    `(define-string-parser ,name
       (loop with ,last-event = nil
             while (not (eof-p))
             do (getc)
                (case current
                  (,field-delimiter
                   (handle-data-event ,field)
                   (setf ,last-event :field))
                  
                  ,@(stops->cases
                     `,line-delimiter
                     `(progn
                        (handle-data-event ,field)
                        (handle-event ,line)
                        (setf ,last-event :line)))
                  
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
             finally (if (not (eq ,last-event :line))
                         (progn
                           (handle-data-event ,field)
                           (handle-event ,line)))
                     (handle-event ,finish)))))
              
                 
