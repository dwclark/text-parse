(defpackage :text-parse-test
  (:nicknames :tpt)
  (:use #:cl #:alexandria #:fiveam #:text-parse))

(in-package :text-parse-test)

(def-suite macro-helpers-test)
(def-suite parsers-test)
(def-suite utils-test)
