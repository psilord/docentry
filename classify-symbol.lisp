(in-package #:docentry)

;; Key Portability Distinctions:

;; Types: Standardized types (e.g., list, number) are portable. However,
;;   the exact structure of numeric or array types may vary between
;;   implementations.
;;
;; SubTypep (Subtype Relationship): This is highly portable. (subtypep
;;   'bit 'integer) is guaranteed to be true.
;;
;; Type-of (Object Type Inspection): Not guaranteed to be portable.
;;   While it returns a valid type, different Common Lisp
;;   implementations (e.g., SBCL vs. CCL) might return different, more
;;   specific types for the same object (e.g., (type-of 1) might return
;;   (integer 0 1) or fixnum).
;;
;; Typep (Type Checking): (typep object type) is portable for checking
;;   if an object belongs to a type.

;;; Out There Features:
;; 1. Explain a stack frame.
;;
;; 2. Trace actual execution, then produce a document with synopsis text
;;    in the order of the trace for functions, concepts, types, etc,
;;    involved. Requires specification of "call this function when
;;    emitting this doc form".


;; very incomplete and kinda wrongish.

(defun classify-symbol/function (sym table)
  ;; NOTE: A function is NOT considered a generic-function for the
  ;; purposes of this implementation.
  ;;
  ;; NOTE: (documentation sym 'function) is unreliable since it gives answers
  ;; back for macros like DEFUN.
  (setf (gethash :function table)
        (cond
          ;; SYM is just a pure symbol
          ((and (symbolp sym)
                (not (macro-function sym))
                (fboundp sym)
                (not (typep (symbol-function sym) 'standard-generic-function)))
           t)
          ;; SYM might be (setf sym)
          ((and (listp sym)
                (eq (first sym) 'cl:setf)
                (symbolp (second sym))
                (= (length sym) 2)
                (fboundp sym)
                (not (typep (fdefinition sym) 'standard-generic-function)))
           t)
          (t
           nil)))
  table)

(defun classify-symbol/generic-function (sym table)
  ;; NOTE: A generic-function is NOT considered a function for the
  ;; purpospes of this implementation.
  (setf (gethash :generic-function table)
        (cond
          ;; SYM is just a pure symbol
          ((and (symbolp sym)
                (not (macro-function sym))
                (fboundp sym)
                (typep (symbol-function sym) 'standard-generic-function))
           t)
          ;; SYM might be (setf sym)
          ((and (listp sym)
                (eq (first sym) 'cl:setf)
                (symbolp (second sym))
                (= (length sym) 2)
                (fboundp sym)
                (typep (fdefinition sym) 'standard-generic-function))
           t)
          (t
           nil)))

  ;; Then, find all the methods and build a list of which ones are
  ;; present. Each entry in the list is (qualifier (specializer)). Order
  ;; doesn't really matter for this list.
  (setf (gethash :methods table)
        (if (gethash :generic-function table)
            (mapcar (lambda (meth)
                      (list
                       (closer-mop::method-qualifiers meth)
                       (mapcar (lambda (specializer)
                                 (if (typep specializer
                                            'closer-mop:eql-specializer)
                                     (list 'eql
                                           (closer-mop:eql-specializer-object
                                            specializer))
                                     (class-name specializer)))
                               (closer-mop:method-specializers meth))))
                    (closer-mop:generic-function-methods (fdefinition sym)))
            nil))
  table)


(defun classify-symbol/type (sym table)
  ;; NOTE: Currently only accepts a single symbol to test, not all type forms.
  ;; NOTE: regulat things like integer, fixnum, deftype stuff, are types.
  ;; NOTE: A structure IS NOT considered a type.
  ;; NOTE: A class IS NOT considered a type.
  (setf (gethash :type table)
        (when (and
               (symbolp sym)
               (not (subtypep sym 'structure-object))
               (not (typep (find-class sym nil) 'standard-class))
               (or (documentation sym 'type)
                   #+sbcl (sb-ext:valid-type-specifier-p sym)
                   #+openmcl (ccl:type-specifier-p sym)
                   #+ecl (c::valid-type-specifier sym)
                   #+clisp (null (nth-value 1 (ignore-errors (ext:type-expand type-specifier))))))
          t))
  table)

(defun classify-symbol/structure (sym table)
  (setf (gethash :structure table)
        (when (and (symbolp sym)
                   (subtypep sym 'structure-object))
          t))
  table)

(defun classify-symbol/class (sym table)
  (setf (gethash :class table)
        (when (and (symbolp sym)
                   (typep (find-class sym nil) 'standard-class))
          t))
  table)

(defun classify-symbol/macro (sym table)
  (setf (gethash :macro table)
        (when (and (symbolp sym)
                   (macro-function sym))
          t))
  table)

(defun classify-symbol/compiler-macro (sym table)
  (setf (gethash :compiler-macro table)
        (when (and (symbolp sym)
                   (compiler-macro-function sym))
          t))
  table)


(defun classify-symbol/dynamic-variable (sym table)
  (setf (gethash :dynamic-variable table)
        (when (and (symbolp sym)
                   (boundp sym))
          t))
  table)

(defun classify-symbol/package (sym table)
  (setf (gethash :package table)
        (when (and (symbolp sym)
                   (find-package sym))
          t))
  table)

(defun classify-symbol (sym &optional (table (make-hash-table :test 'eq)))
  (classify-symbol/function sym table)
  (classify-symbol/generic-function sym table)
  (classify-symbol/type sym table)
  (classify-symbol/class sym table)
  (classify-symbol/macro sym table)
  (classify-symbol/compiler-macro sym table)
  (classify-symbol/structure sym table)
  (classify-symbol/dynamic-variable sym table)
  (classify-symbol/package sym table))

(defun dump/classify-symbol (sym)
  (maphash (lambda (key value)
             (format t "  ~(~S~) -> ~(~S~)~%" key value))
           (classify-symbol sym)))
