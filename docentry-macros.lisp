(in-package #:docentry)

;; I debate instead producing tolevel forms that instead evaluate to
;; code that inserts the data into the right place as opposed to the
;; macro, itself, at expansion time, requiring the necessary variable,
;; (generic and not) functions, types, and objects being available.

;; This file implements the docentry macro API.

(defmacro in-docentry-package (package-designator)
  (let ((pkg (find-package package-designator)))
    (if pkg
        (setf (doc-package *docdb*) pkg)
        (error "No such package: ~S~%Must define the package first!"
               package-designator))))

(defmacro docindex (&body data)
  (declare (ignore data))
  nil)

;; Out of source doc forms.
(defmacro docentry (id-spec domain-spec &body toplevel-forms)
  ;; Since we ALWAYS need to ensure the symbol in the id-sec we are interning
  ;; gows into the right package, we must always check that it is defined.
  ;; The one case where this might bit us is when we're doing a docnetry
  ;; for a package, in which case the user might have to indicate the keyword
  ;; or cl-user or some package like that.
  (unless (doc-package *docdb*)
    (error "The DOCENTRY macro doesn't know in what package to intern syms!~%
Please use (IN-DOC-PACKAGE <pkgname>) to specify the page being documented!"))

  ;; TODO: This prolly needs some merging understanding. Currently it
  ;; just wipes out the current toplevel-attrs and replaces them
  ;; wholesale.
  (let ((toplevel-attr-table
          (get-docdb-toplevel-attr-table *docdb* domain-spec id-spec)))
    (when toplevel-attr-table
      (clrhash toplevel-attr-table)))

  (loop
    :for tform :in toplevel-forms
    :for toplevel-attr-tag = (car tform)
    :for contents = (cdr tform)
    :for setter-p = (and (consp id-spec) (eq (first id-spec) 'cl:setf))
    :for pkg-id-spec = (if setter-p
                           (list 'cl:setf
                                 (intern (symbol-name (second id-spec))
                                         (doc-package *docdb*)))
                           (intern (symbol-name id-spec)
                                   (doc-package *docdb*)))
    :do (insert-toplevel-attribute *docdb* domain-spec pkg-id-spec
                                   toplevel-attr-tag setter-p contents)))
