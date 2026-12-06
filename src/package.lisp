(defpackage :text-parse
  (:nicknames :tp)
  (:use #:cl #:alexandria)
  (:export #:*universal-eol* #:*standard-eol* #:*unix-eol*
           #:to-buffer #:data-in-buffer-p #:handle-buffer #:handle-no-buffer #:parse-region
           #:more? #:current #:next #:move #:pass-n-chars
           #:define-line-parser #:define-csv-parser #:define-properties-parser
           #:define-json-parser))
