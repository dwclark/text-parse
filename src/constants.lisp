(in-package :text-parse)

(defparameter *universal-newlines*
  '(#\Linefeed (#\Return :? #\Linefeed) #\Vt #\Page #\Fs #\Gs #\Rs #\Next-Line #\LINE_SEPARATOR #\PARAGRAPH_SEPARATOR))

(defparameter *universal-sentinel* (code-char #xFFFF))

(defparameter *standard-eol* '(#\Newline (#\Return :? #\Newline)))
    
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
