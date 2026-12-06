(asdf:defsystem #:text-parse
  :description "Text Parsing"
  :author "David Clark <daveloper9000@gmail.com>"
  :license  "Apache 2"
  :version "0.0.1"
  :serial t
  :depends-on ("alexandria")
  :components ((:file "src/package")
               (:file "src/constants")
               (:file "src/utils")
               (:file "src/framework")
               (:file "src/line-parser")
               (:file "src/csv-parser")
               (:file "src/properties-parser")
               (:file "src/json-parser")))

(asdf:defsystem #:text-parse/test
  :description "Text Parse Tests"
  :author "David Clark <daveloper9000@gmail.com>"
  :license  "Apache 2"
  :version "0.0.1"
  :serial t

  :depends-on ("text-parse" "fiveam" "alexandria" "uiop")

  :components ((:file "test/package")
               (:file "test/utils")
               (:file "test/parsers-test")
               (:file "test/json-parser-test")))

