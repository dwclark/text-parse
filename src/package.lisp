(defpackage :text-parse
  (:nicknames :tp)
  (:use #:cl #:alexandria)
  (:export #:*universal-newlines* #:*universal-sentinel* #:*standard-eol* #:*unix-eol*
           #:define-line-parser))
