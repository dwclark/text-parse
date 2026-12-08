(in-package :text-parse)

(defmacro define-json-parser (name buffer no-buffer &key (context-type 't) (finalizer 'identity))
  `(define-parser-function ,name ,context-type ,finalizer
     (define-parser-string input
       (define-parser-output context '(#\Newline)
         ;; This list stuff really doesn't add much to the execution time.
         ;; The no-op version rips through the data at 675 MB/s or more
         ;; It's the allocating version that costs a lot.
         ;; It looks like the slowest cost in the allocating functions is string allocation,
         ;; followed by float allocation.
         (let ((the-stack nil)
               (stack-fresh t))
           (labels ((container-state ()
                      (let ((top (car the-stack)))
                        (if (or (null top) (eq :start-object top) (eq :start-array top))
                            (values top top)
                            (values top (cadr the-stack)))))

                    (push-array-container (stack-event top)
                      (ecase top
                        (:comma
                         (if (or (eq :value stack-event) (eq :start-array stack-event) (eq :start-object stack-event))
                             (progn (pop the-stack)
                                    (push stack-event the-stack))
                             (error "~A not possible after comma" stack-event)))
                        
                        (:value
                         (pop the-stack)
                         (cond ((eq :comma stack-event)
                                (push :comma the-stack))
                               ((eq :end-array stack-event)
                                (pop the-stack)
                                (push :value the-stack))
                               (t (error "~A not possible after value" stack-event))))

                        (:start-array
                         (cond ((or (eq :value stack-event) (eq :start-array stack-event) (eq :start-object stack-event))
                                (push stack-event the-stack))
                               ((eq :end-array stack-event)
                                (pop the-stack)
                                (push :value the-stack))
                               (t (error "~A not possible after start-array" stack-event))))))

                    (ensure-key (event)
                      (if (eq :string event)
                          (push :key the-stack)
                          (error "key must be string"))
                      :key)
                          
                    (push-object-container (event stack-event top)
                      (let ((to-send event))
                        (ecase top
                          (:comma
                           (pop the-stack)
                           (setf to-send (ensure-key event)))

                          (:key
                           (if (eq :colon stack-event)
                               (progn (pop the-stack)
                                      (push :colon the-stack))
                               (error "colon must come after key")))

                          (:colon
                           (if (or (eq :value stack-event) (eq :start-array stack-event) (eq :start-object stack-event))
                               (progn (pop the-stack)
                                      (push stack-event the-stack))
                               (error "~A can't follow colon" stack-event)))

                          (:value
                           (pop the-stack)
                           (cond ((eq :comma stack-event)
                                  (push :comma the-stack))

                                 ((eq :end-object stack-event)
                                  (pop the-stack)
                                  (push :value the-stack))

                                 (t (error "expected comma or end object"))))
                          
                          (:start-object
                           (setf to-send (ensure-key event))))

                        to-send))

                    (push-nil-container (stack-event top)
                      (if (and stack-fresh (null top))
                          (progn (push stack-event the-stack)
                                 (setf stack-fresh nil))
                          (error "stack in an invalid state")))
                    
                    (push-stack (event stack-event is-buffered)
                      (let ((to-send event))
                        (multiple-value-bind (top container) (container-state)
                          (cond ((eq :start-array container)
                                 (push-array-container stack-event top))
                                ((eq :start-object container)
                                 (setf to-send (push-object-container event stack-event top)))
                                ((null container)
                                 (push-nil-container stack-event top))
                                (t (error "stack is in an invalid state"))))

                        (if event
                            (if is-buffered
                                (handle-buffer ,buffer to-send)
                                (handle-no-buffer ,no-buffer to-send)))))

                    (cleanup-stack ()
                      (handle-no-buffer ,no-buffer :eof)
                      (if (/= 1 (length the-stack))
                          (error "stack has incorrect number of elements at end"))
                      (return-now)))

             (declare (inline container-state push-array-container ensure-key push-object-container push-nil-container cleanup-stack push-stack))
             
             ;;TODO inline the above labels functions
             (parse-region top-level
                           ;;whitespace handling
                           ((#\Space #\Tab #\Newline #\Return) (move))
                           
                           ;; string handling
                           (#\" (move)
                                (parse-region string-region
                                              (#\" (move)
                                                   (push-stack :string :value t)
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
                                             (push-stack (if is-float :float :integer) :value t)
                                             (cleanup-stack))
                                            (t (push-stack (if is-float :float :integer) :value t)
                                               (return-from number-region)))))
                           ;; null handling
                           (#\n (pass-n-chars 3 (lambda (c1 c2 c3)
                                                  (if (not (and (char= #\u c1)
                                                                (char= #\l c2)
                                                                (char= #\l c3)))
                                                      (error "expecting null"))))

                                (push-stack :null :value nil)
                                (move))
                           
                           ;; true handling
                           (#\t (pass-n-chars 3 (lambda (c1 c2 c3)
                                                  (if (not (and (char= #\r c1)
                                                                (char= #\u c2)
                                                                (char= #\e c3)))
                                                      (error "expecting true"))))

                                (push-stack :true :value nil)
                                (move))
                           
                           ;;false handling
                           (#\f (pass-n-chars 4 (lambda (c1 c2 c3 c4)
                                                  (if (not (and (char= #\a c1)
                                                                (char= #\l c2)
                                                                (char= #\s c3)
                                                                (char= #\e c4)))
                                                      (error "expecting false, got ~c~c~c~c~c" #\f c1 c2 c3 c4))))
                                
                                (push-stack :false :value nil)
                                (move))
                           
                           ;; separator handling
                           (#\: (push-stack 'nil :colon nil) (move))
                           (#\, (push-stack 'nil :comma nil) (move))
                           
                           ;; start/end object/array
                           (#\{ (push-stack :start-object :start-object nil) (move))
                           (#\} (push-stack :end-object :end-object nil) (move))
                           (#\[ (push-stack :start-array :start-array nil) (move)) 
                           (#\] (push-stack :end-array :end-array nil) (move))
                           
                           (:eof (cleanup-stack)))))))))
