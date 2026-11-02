(in-package :text-parse)

(defmacro empty-handler (context buffer start end)
  'nil)

(defmacro define-line-parser (name &key markers (eol 'empty-handler) (finish 'empty-handler))
  `(define-string-parser ,name
     (loop while (not (eof-p))
           do (putc-until ,markers)
              (handle-data-event ,eol)
           finally (handle-event ,finish))))

#|(defmacro define-csv-parser (name &key (field-delimiter #\,) (quote-char #\")
                                    (line-delimiter #.*standard-eol*) (field 'empty-handler) (line 'empty-handler))
  `(define-string-parser ,name
       (loop with num-fields = 0
             with current-fields = 0
             while (not (eof-p))
do
|#
