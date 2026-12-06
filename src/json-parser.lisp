(in-package :text-parse)

(defmacro define-json-parser (name buffer no-buffer &key (context-type 't))
  `(define-parser-function ,name ,context-type
     (define-parser-string input
       (define-parser-output context '(#\Newline)
         (let ((the-stack nil))
           (labels ((cleanup-stack ()
                      (if (eq :data (first the-stack))
                          (pop the-stack))
                      
                      (if (null the-stack)
                          (return-now)
                          (error "stack is imbalanced")))

                    (handle-data (event is-buffered)
                      (if is-buffered
                          (handle-buffer ,buffer event)
                          (handle-no-buffer ,no-buffer event))
                      (push :data the-stack))

                    (handle-stack-data (event is-buffered)
                      (if the-stack
                          (let ((top (first the-stack)))
                            (cond ((and (eq :string event)
                                        (eq :start-object top))
                                   (handle-data :key t))
                                  
                                  ((eq :start-array top)
                                   (handle-data event is-buffered))
                                  
                                  ((or (eq :comma top) (eq :colon top))
                                   (pop the-stack)
                                   (handle-data event is-buffered))

                                  (t (error "misplaced ~A" event))))
                          (handle-data event is-buffered)))

                    (handle-comma ()
                      (if (and the-stack
                               (eq :data (first the-stack))
                               (or (eq :start-object (second the-stack))
                                   (eq :start-array (second the-stack))))
                          (progn
                            (pop the-stack)
                            (push :comma the-stack))
                          (error "misplaced or dangling comma")))

                    (handle-colon ()
                      (if (and the-stack
                               (eq :data (first the-stack))
                               (eq :start-object (second the-stack)))
                          (progn
                            (pop the-stack)
                            (push :colon the-stack))
                          (error "misplaced colon")))

                    (handle-start (event)
                      (let ((1st (first the-stack)))
                        (cond ((or (not the-stack)
                                   (eq :start-array 1st))
                               (push event the-stack))

                              ((or (eq :colon 1st)
                                   (and (eq :comma 1st)
                                        (not (eq :start-object (second the-stack)))))
                               (pop the-stack)
                               (push event the-stack))

                              (t (error "illegal ~A" event)))))

                    (handle-end (event)
                      (if (eq :data (first the-stack))
                          (pop the-stack))
                      
                      (ecase (first the-stack)
                        (:start-array (if (eq event :end-array)
                                          (progn
                                            (pop the-stack)
                                            (push :data the-stack))
                                          (error "mismatched start-array with ~A" event)))
                        (:start-object (if (eq event :end-object)
                                           (progn
                                             (pop the-stack)
                                             (push :data the-stack))
                                           (error "mismatched start-object with -A" event))))))
             
             ;;TODO inline the above labels functions
             (parse-region top-level
                           ;;whitespace handling
                           ((#\Space #\Tab #\Newline #\Return) (move))
                           
                           ;; string handling
                           (#\" (move)
                                (parse-region string-region
                                              (#\" (move)
                                                   (handle-stack-data :string t)
                                                   (return-from string-region))
                                              (#\\ (move)
                                                   (ecase current
                                                     ((#\" #\\ #\/) (to-buffer current))
                                                     (#\b (to-buffer #\Backspace))
                                                     (#\f (to-buffer #\Formfeed))
                                                     (#\n (to-buffer #\Newline))
                                                     (#\r (to-buffer #\Return))
                                                     (#\t (to-buffer #\Tab))
                                                     (#\u (to-buffer (pass-n-chars 4 4-digit-unicode))))
                                                   (move))
                                              (:eof (error "got eof before found \" character"))
                                              (t (move)
                                                 (to-buffer loop-current))))
                           
                           ;; number handling
                           ((#\- #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9)
                            (let ((is-float nil))
                              (to-buffer loop-current)
                              (move)
                              (parse-region number-region
                                            ((#\- #\+ #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9)
                                             (to-buffer loop-current)
                                             (move))
                                            ((#\. #\e #\E)
                                             (to-buffer loop-current)
                                             (setf is-float t)
                                             (move))
                                            (:eof
                                             (handle-stack-data (if is-float :float :integer) t)
                                             (cleanup-stack))
                                            (t (handle-stack-data (if is-float :float :integer) t)
                                               (return-from number-region)))))
                           ;; null handling
                           (#\n (pass-n-chars 3 (lambda (c1 c2 c3)
                                                  (if (not (and (char= #\u c1)
                                                                (char= #\l c2)
                                                                (char= #\l c3)))
                                                      (error "expecting null"))))
                                (move)
                                (handle-stack-data :null nil))
                           
                           ;; true handling
                           (#\t (pass-n-chars 3 (lambda (c1 c2 c3)
                                                  (if (not (and (char= #\r c1)
                                                                (char= #\u c2)
                                                                (char= #\e c3)))
                                                      (error "expecting true"))))
                                (move)
                                (handle-stack-data :true nil))
                           
                           ;;false handling
                           (#\f (pass-n-chars 4 (lambda (c1 c2 c3 c4)
                                                  (if (not (and (char= #\a c1)
                                                                (char= #\l c2)
                                                                (char= #\s c3)
                                                                (char= #\e c4)))
                                                      (error "expecting false, got ~c~c~c~c~c" #\f c1 c2 c3 c4))))
                                (move)
                                (handle-stack-data :false nil))
                           
                           ;; separator handling
                           (#\: (handle-colon) (move))
                           (#\, (handle-comma) (move))
                           
                           ;; start/end object/array
                           (#\{ (handle-start :start-object) (move))
                           (#\} (handle-end :end-object) (move))
                           (#\[ (handle-start :start-array) (move))
                           (#\] (handle-end :end-array) (move))
                           
                           (:eof (cleanup-stack)))))))))
  
