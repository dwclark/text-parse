(defpackage :text-parse
  (:nicknames :tp)
  (:use #:cl #:alexandria)
  (:export #:current #:contents #:getc #:putc #:peekc #:eof-p #:reset
           #:*json-escape-mapping* #:*json-whitespace* #:*unix-eol* #:*standard-eol*
           #:hex->char #:putc-until #:ignore-while #:define-string-parser #:handle-windows-eol))
