;;;; docentry.lisp

(in-package #:docentry)


;; Testing

(defpackage #:test-docentry
  (:use :cl)
  (:export #:xxx-0
           #:xxx-1
           #:xxx-2
           #:xxx-3
           #:xxx-4
           #:xxx-5
           #:xxx-6
           #:xxx-7
           #:xxx-8
           #:xxx-9))

(in-package #:test-docentry)

(defun xxx-0 (x y)
  (+ x y))
(define-compiler-macro xxx-0 (&whole form arg0 arg1)
  `(+ ,arg0 ,arg1)
  form)
(defparameter xxx-1 "thingy")
(defvar xxx-2 "stuff")
;; See about poking closer-to-mop or other things to extract documentation
;; strings from slots.
(defclass xxx-3 () ())
(defstruct xxx-4 a b c)
;; use closer-to-mop to extract method combinations and individual method
;; signatures for defmethod specific docs.
(defgeneric xxx-5 (a b c))
(defmethod xxx-5 (a b c))
(defmethod xxx-5 ((a integer) b c))
(defmethod xxx-5 ((a integer) (b integer) c))
(defmethod xxx-5 ((a integer) (b integer) (c integer)))
(defmethod xxx-5 ((a (eql 10)) (b (eql 20)) (c (eql 30))))
(deftype xxx-6 () 'integer)
(defmacro xxx-7 (s)
  `(1+ ,s))
(defpackage #:xxx-8
  (:use #:cl))
(defgeneric xxx-9 (a b c))
(defmethod xxx-9 :before (a b c))
(defmethod xxx-9 (a b c))
(defmethod xxx-9 :after (a b c))

;; NOTES: If a docentry exists in a function outside. the default is to
;; merge/overlay the function information over the external docentry's
;; information. If this default becomes a problem, I'll deal with it later.




;; render an entire docentry according to a schema of ordered toplevel
;; entries.






;; global symbol-macro-like index for one stop shopping?
;; (docindex
;;   (bib-bookfoo (bib :title "BookFoo" :name "Smith, John"
;;                     :publisher "Harper" :date "1976"))
;;   (url-bookfoo (url "BookFoo" "https://some.reference.link/foo.pdf")))

;; We do our documentation in the doc package always.
(in-package #:docentry)
(in-docentry-package #:test-docentry) ;; The package holding definition symbols

;; Above tells the docentry macro to reintern certain symbols from the
;; indicated package in subsequent the docentry forms. Then if the package
;; name changes there is just one place to fix it. This must be set for
;; every new package that the docentry stuff is for.

(docentry xxx-0 (:function)
  (synopsis "This is one line that describes the function.")
  (lambda-list
   (req
    (a "Describe arg a") ; arg symbols are interned into doc-package
    (b "Describe arg b"))
   (opt nil)
   (key nil)
   (more nil)
   (whole nil)
   (aux nil)
   (env nil)
   (body nil)
   (allow-other-keys nil))
  (returns
   (value "Description of first value.")
   (value "Description of second value.")
   (value (html-lite
           (p "This value has")
           (ul
            (li "one of three,")
            (li "two of three,")
            (li "and finally three of three parts.")))))
  (side-effects "None.")
  (description
   (html-lite
    (p "This is the rest of the function docstring, including other DSL
formatting stuff. There is a lot more here and it could be a markup DSL
too if desired as well. This text is always whitespace reformatted and
relayed out in accordance to the display.")
    (ul (li "some" "forms")
        (li "some" "more" "forms")
        (li "and" "some" "more"))
    (p "More description stuff.")
    (dl (dt "thing")
        (dd "description of thing")
        (dt "stuff")
        (dd "description of stuff"))))

  ;; TODO: Can't do (examples ....) yet because it'll read the example
  ;; code in the wrong package. Leave that for later.
  (sources bib-bookfoo)
  (see-also index-0)

  ;; Any used index symbol not in the local index is checked for in the
  ;; dui global index, and if not there becomes a broken ref.
  (index ;; local-index symbol-macro-like replacement
   (index-0 (docentry::xxx-0 (:compiler-macro)))))

(docentry (cl:setf xxx-0) (:function)
  (description
   "This is a setter function docstring"))

(docentry xxx-0 (:compiler-macro)
  (description
   "This is a compiler-macro docstring"))

(docentry xxx-9 (:generic-function)
  (description
   "This is docs on the basic generic function"))

(docentry xxx-9 (:method ((:before) (t t t)))
  (description
   "This is a generic function, docs specialized to a before method."))

(docentry xxx-9 (:method (nil (t t t)))
  (description
   "This is a generic function, docs specialized to a primary method."))

(docentry xxx-9 (:method ((:after) (t t t)))
  (description
   "This is a generic function, docs specialized to an after method."))
