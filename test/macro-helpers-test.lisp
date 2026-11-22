(declaim (optimize (debug 3) (safety 3) (speed 0)))

(in-package :text-parse-test)

(in-suite macro-helpers-test)

(test handle-region->loop
  (is (equal '(LOOP DO
               (CASE CURRENT
                 (#\a (PRINT-A))
                 (#\b (PRINT-B))))
             (tp::handle-region->loop '((#\a (print-a)) (#\b (print-b))) '(\#Newline) #\0)))

  (is (equal '(LOOP DO
               (CASE CURRENT
                 (#\a (PRINT-A))
                 (#\0 (FINISH-PARSE))))
             (tp::handle-region->loop '((#\a (print-a)) (:eof (finish-parse))) '(\#Newline) #\0)))
  
  (is (equal '(LOOP DO
               (CASE CURRENT
                 (#\a (PRINT-A))
                 (#\Newline (FINISH-LINE))))
             (tp::handle-region->loop '((#\a (print-a)) (:eol (finish-line))) '(#\Newline) #\0)))

  (is (equal '(LOOP DO (CASE CURRENT
                         (#\a (PRINT-A))
                         (#\b (PRINT-B))
                         (OTHERWISE (PUTC) (GETC))))
             (tp::handle-region->loop '((#\a (print-a)) (#\b (print-b)) (otherwise (putc) (getc))) '(\#Newline) #\0)))

  (is (equal '(LOOP DO (CASE CURRENT
                         (#\a (PRINT-A))
                         (#\Return
                          (IF (CHAR= #\Newline (PEEKC))
                              (PROGN (GETC) (FINISH-LINE))
                              (PROGN (FINISH-LINE))))))
             (tp::handle-region->loop '((#\a (print-a)) (:eol (finish-line))) '((#\Return :? #\Newline)) #\0)))

  (is (equal '(LOOP DO (CASE CURRENT
                         (#\a (PRINT-A) (GETC))
                         (#\Newline (FINISH-LINE) (MORE-TO-FINISH) (GETC))
                         (#\Return
                          (IF (CHAR= #\Newline (PEEKC))
                              (PROGN (GETC) (FINISH-LINE) (MORE-TO-FINISH) (GETC))
                              (PROGN (FINISH-LINE) (MORE-TO-FINISH) (GETC))))
                         (#\0 (FINISH-ALL))))
             (tp::handle-region->loop '((#\a (print-a) (getc)) (:eol (finish-line) (more-to-finish) (getc)) (:eof (finish-all)))
                                      '(#\Newline (#\Return :? #\Newline)) #\0)))
  )
