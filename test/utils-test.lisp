(declaim (optimize (debug 3) (safety 3) (speed 0)))

(in-package :text-parse-test)

(in-suite utils-test)

(test test-pa-basics
  (let ((init (tp::pa-make-indices)))
    (is (zerop (tp::pa-count init)))
    (is (= 1 (tp::pa-base-index 0)))
    (is (= 4 (tp::pa-base-index 1)))

    (tp::pa-update-triple init 1 tp::+ro-id+ 0)
    (is (= (aref init 1) tp::+ro-id+))
    (is (= (aref init 2) 0))
    (is (= (aref init 3) 1))
    (tp::pa-update-triple init 4 tp::+comp-id+ 9)
    (is (= (aref init 4) tp::+comp-id+))
    (is (= (aref init 5) 9))
    (is (= (aref init 6) 10))))

(test test-basic-run
  (let ((ro "123456789")
        (comp "abc")
        (ro-pos -1)
        (comp-pos -1)
        (base 1)
        (indices (tp::pa-make-indices)))
    (dotimes (count 3)
      (incf ro-pos)
      (tp::pa-update-indices indices base #.tp::+ro-id+ ro-pos))

    (dotimes (count 3)
      (incf comp-pos)
      (tp::pa-update-indices indices base #.tp::+comp-id+ comp-pos))

    (dotimes (count 3)
      (incf ro-pos)
      (tp::pa-update-indices indices base #.tp::+ro-id+ ro-pos))

    (is (= 3 (tp::pa-count indices)))
    (is (not (tp::pa-simple-p indices)))
    (is (equal "123abc456" (tp::pa-to-string ro comp indices)))))
    
    
        
