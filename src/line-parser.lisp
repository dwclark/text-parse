(in-package :text-parse)

(defmacro define-line-parser (name buffer no-buffer &key (context-type 't) (finalizer 'identity) (eol ''(#\Linefeed (#\Return #\Linefeed))))
  `(define-parser-function ,name ,context-type ,finalizer
     (define-parser-string input
       (define-parser-output context ,eol
         (parse-region top-level
                       (:eol (handle-buffer ,buffer :eol) (move))
                       (:eof (if (data-in-buffer-p)
                                 (handle-buffer ,buffer :eol))
                             (handle-no-buffer ,no-buffer :eof))
                       (t (to-buffer loop-current) (move)))))))

