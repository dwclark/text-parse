(asdf:defsystem #:text-parse
  :description "Text Parsing"
  :author "David Clark <daveloper9000@gmail.com>"
  :license  "Apache 2"
  :version "0.0.1"
  :serial t
  :depends-on ("alexandria")
  :components ((:file "src/package")
               (:file "src/utils")
               (:file "src/constants")
               (:file "src/parse-macros")
               (:file "src/parsers")))

(asdf:defsystem #:text-parse-tests
  :description "Text Parse Tests"
  :author "David Clark <daveloper9000@gmail.com>"
  :license  "Apache 2"
  :version "0.0.1"
  :serial t

  :depends-on ("text-parse" "fiveam" "alexandria" "uiop")

  :components ((:file "test/basic")))

