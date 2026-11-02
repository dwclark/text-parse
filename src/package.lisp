(defpackage :text-parse
  (:nicknames :tp)
  (:use #:cl #:alexandria)
  (:export #:current #:getc #:putc #:peekc #:eof-p #:handle-data-event #:handle-event
           #:*json-escape-mapping* #:*json-whitespace* #:*unix-eol* #:*standard-eol*
           #:hex->char #:putc-until #:ignore-while #:define-string-parser #:handle-windows-eol
           #:define-line-parser #:define-csv-parser #:stops->cases))
