(in-package :text-parse)

;; This is fine since it defines all of the returns
(defparameter *json-escape-mapping*
  '((#\" #\")
    (#\\ #\\)
    (#\b #\Backspace)
    (#\t #\Tab)
    (#\n #\Newline)
    (#\f #\Form)
    (#\r #\Return)
    (#\/ #\/)
    (#\u (hex->char 4))))

(defparameter *standard-csv-escape-mapping*
  '((#\" #\" #\")))

(defparameter *json-whitespace*
  '(#\Space #\Tab #\Newline #\Return))

(defparameter *standard-eol* '(#\Newline (#\Return :? #\Newline)))
    
(defparameter *unix-eol* '(#\Newline))

