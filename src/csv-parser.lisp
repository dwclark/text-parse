(in-package :text-parse)

(defmacro define-csv-parser (name buffer no-buffer
                             &key (context-type 't) (finalizer 'identity) (sep-char #\,) (quote-char #\")
                             (eol ''(#\Linefeed (#\Return #\Linefeed))))
  `(define-parser-function ,name ,context-type ,finalizer
     (define-parser-string input
       (define-parser-output context ,eol
         (let ((pending-data nil))
           (declare (type boolean pending-data))
           (parse-region top-level
                         (,sep-char (setf pending-data t)
                                    (handle-buffer ,buffer :field)
                                    (move))
                         (,quote-char (setf pending-data t)
                                      (move)
                                      (parse-region quoted-level
                                                    (,quote-char (move)
                                                                 (if (char= ,quote-char current)
                                                                     (progn
                                                                       (to-buffer ,quote-char)
                                                                       (move))
                                                                     (return-from quoted-level)))
                                                    (:eof (error "unexpected eof"))
                                                    (t (to-buffer loop-current) (move))))
                         (:eol (setf pending-data nil)
                               (handle-buffer ,buffer :field)
                               (handle-no-buffer ,no-buffer :row)
                               (move))
                         (:eof (if pending-data
                                   (progn
                                     (handle-buffer ,buffer :field)
                                     (handle-no-buffer ,no-buffer :row)))
                               (handle-no-buffer ,no-buffer :eof))
                         (t (setf pending-data t)
                            (to-buffer loop-current)
                            (move))))))))

