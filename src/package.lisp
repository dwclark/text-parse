(defpackage :text-parse
  (:nicknames :tp)
  (:use #:cl #:alexandria)
  (:export #:*universal-newlines* #:*universal-sentinel* #:*standard-eol* #:*unix-eol*
           #:putc #:data-p #:handle-buffer #:handle-no-buffer #:handle-region
           #:current #:eof-p #:getc #:peekc #:pass-n-chars
           #:define-line-parser #:define-csv-parser #:define-properties-parser))
