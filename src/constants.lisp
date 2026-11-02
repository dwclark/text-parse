(in-package :text-parse)

;; This is fine since it defines all of the returns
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

;; TODO: Changes these to something easier to handle
;; Also need to specify a syntax for something being optional or required (i.e. return
;; is valid by itself or not valid by itself).
;; Also need a way to count chars to take care of cases with stray commas or no commas
(defvar *standard-eol*
  '((#\Newline nil)
    (#\Return (handle-windows-eol))))
    
(defvar *unix-eol* '((#\Newline nil)))

