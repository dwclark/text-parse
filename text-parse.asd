(asdf:defsystem #:text-parse
  :description "Text Parsing"
  :author "David Clark <daveloper9000@gmail.com>"
  :license  "Apache 2"
  :version "0.0.1"
  :serial t
  :depends-on ("alexandria")
  :components ((:file "src/package")
               (:file "src/constants")
               (:file "src/macro-helpers")
               (:file "src/base-macros")
               (:file "src/parsers")))

(asdf:defsystem #:text-parse/test
  :description "Text Parse Tests"
  :author "David Clark <daveloper9000@gmail.com>"
  :license  "Apache 2"
  :version "0.0.1"
  :serial t

  :depends-on ("text-parse" "fiveam" "alexandria" "uiop")

  :components ((:file "test/package")
               (:file "test/utils")
               (:file "test/macro-helpers-test")
               (:file "test/parsers-test")))

