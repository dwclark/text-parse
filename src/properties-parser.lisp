(in-package :text-parse)

(defmacro define-properties-parser (name buffer no-buffer &key (context-type 't) (finalizer 'identity))
  `(define-parser-function ,name ,context-type ,finalizer
     (define-parser-string input
       (define-parser-output context '(#\Linefeed (#\Return #\Linefeed))
         (labels ((skip-key-separator ()
                    (parse-region key-separator
                                  ((#\Space #\Tab #\Form #\= #\:) (move))
                                  (t (return-from key-separator))))
                  
                  (skip-normal-whitespace ()
                    (parse-region normal-whitespace
                                  ((#\Space #\Tab #\Form) (move))
                                  (t (return-from normal-whitespace))))
                  
                  (handle-escaped-eol ()
                    (if (and (char= #\Return current)
                             (char= (next) #\Newline))
                        (move))
                    (move)
                    (skip-normal-whitespace))

                  (handle-escape ()
                    (move)
                    (case current
                      ((#\Newline #\Return) (handle-escaped-eol))
                      (#\u (to-buffer (pass-n-chars 4 4-digit-unicode)) (move))
                      (#\r (to-buffer #\Return) (move))
                      (#\f (to-buffer #\Form) (move))
                      (#\n (to-buffer #\Newline) (move))
                      (#\t (to-buffer #\Tab) (move))
                      (t (to-buffer current) (move)))))

           (declare (inline skip-key-separator skip-normal-whitespace handle-escaped-eol handle-escape))
           
           (parse-region top-level-region
                         ((#\# #\!) (move)
                                    (parse-region comment-region
                                                  (:eof (handle-no-buffer ,no-buffer :eof)
                                                        (return-now))
                                                  (:eol (move)
                                                        (return-from comment-region))
                                                  (t (move))))
                       
                         (t
                          (skip-normal-whitespace)
                          (parse-region key-region
                                        ((#\Space #\: #\=)
                                         (handle-buffer ,buffer :key)
                                         (move)
                                         (skip-key-separator)
                                         (parse-region value-region
                                                       (:eof (handle-buffer ,buffer :value)
                                                             (handle-no-buffer ,no-buffer :eof)
                                                             (return-now))
                                                       
                                                       (:eol (handle-buffer ,buffer :value)
                                                             (move)
                                                             (return-from key-region))
                                                       
                                                       (#\\ (handle-escape))
                                                       
                                                       (t (to-buffer loop-current)
                                                          (move))))
                                        
                                        (#\\ (handle-escape))
                                        
                                        (:eol (if (data-in-buffer-p)
                                                  (progn
                                                    (handle-buffer ,buffer :key)
                                                    (handle-buffer ,buffer :value)))
                                              (move)
                                              (return-from key-region))
                                        
                                        (:eof (if (data-in-buffer-p)
                                                  (progn
                                                    (handle-buffer ,buffer :key)
                                                    (handle-buffer ,buffer :value)))
                                              (handle-no-buffer ,no-buffer :eof)
                                              (return-now))
                                        
                                        (t (to-buffer loop-current) (move))))))))))
