(in-package :text-parse)

(defparameter *universal-eol*
  '(#\Newline (#\Return #\Newline) #\Vt #\Page #\Fs #\Gs #\Rs #\Next-Line #\LINE_SEPARATOR #\PARAGRAPH_SEPARATOR))

(defparameter *standard-eol* '(#\Newline (#\Return #\Newline)))
    
(defparameter *unix-eol* '(#\Newline))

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
