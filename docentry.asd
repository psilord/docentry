;;;; docentry.asd

(asdf:defsystem #:docentry
  :description "A Common Lisp Documentation System"
  :author "Peter Keller <psilord@disaffectedhuman.com>"
  :license "MIT"
  :version "0.0.1"
  :encoding :utf-8
  :depends-on (#:alexandria #:str #:closer-mop)
  :serial t
  :components ((:file "package")
               (:file "classify-symbol")
               (:file "docdb")
               (:file "reflow-and-render-markup")
               (:file "render-docentry")
               (:file "docentry-macros")
               (:file "docentry")))
