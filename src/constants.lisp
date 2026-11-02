(in-package :text-parse)

(defvar *json-escape-mapping*
  '((#\" #\")
    (#\\ #\\)
    (#\b #\Backspace)
    (#\t #\Tab)
    (#\n #\Newline)
    (#\f #\Form)
    (#\r #\Return)
    (#\/ #\/)
    (#\u (hex->char 4))))

(defvar *json-whitespace*
  '(#\Space #\Tab #\Newline #\Return))

(defvar *standard-eol*
  '((#\Newline nil)
    (#\Return (handle-windows-eol))))
    
(defvar *unix-eol* '((#\Newline nil)))
