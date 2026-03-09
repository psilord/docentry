(in-package #:docentry)



;; general storage format:

;; (setf (u:href domain-spec id-spec toplevel-attr) value)
;;
;; (setf (u:href table '(:function) 'pkg:xxx-0 'description) '(html-lite ...))
;; (setf (u:href table '(:function) '(setf pkg:xxx-0) 'values) '(values ...))




(defclass docdb ()
  (;; Current docentry package instance into which we intern certain
   ;; symbols from DOCENTRY and DOCINDEX macros.
   (%doc-package :accessor doc-package
                 :initarg :doc-package)

   ;; Hash Table: "domain-spec"
   ;; Equality test: EQUAL
   ;; Key: domain-spec
   ;; Value: Hash Table: "id-spec"
   ;;         Eqaulity test: EQUAL
   ;;         Key: id-spec
   ;;         Value: Hash Table "toplevel-attr"
   ;;                Equality test: EQL
   ;;                Key: toplevel-attr-name
   ;;                Value: any-object
   (%domain-specs :accessor domain-specs
                  :initarg :domain-specs
                  :initform (make-hash-table :test #'equal))
   ;; Global index
   ;; Key: symbol
   ;; Value: any object
   (%index :accessor index
           :initarg :index
           :initform (make-hash-table :test #'eq))))

(defun make-docdb (&rest init-args)
  (apply #'make-instance 'docdb init-args))

(defparameter *docdb* (make-docdb))

(defun clear-docdb (docdb)
  (clrhash (domain-specs docdb)))

;; My kingdom for u:href.

(defun get-docdb-domain-spec-table (docdb)
  (let ((domain-spec-table (domain-specs docdb)))
    (if domain-spec-table
        (values domain-spec-table t nil)
        (values nil nil :no-domain-spec-table))))

(defun get-docdb-id-spec-table (docdb domain-spec)
  "Returns the id-spec-table assocated with the domain-spec"
  (multiple-value-bind (id-spec-table idst-present-p)
      (gethash domain-spec (domain-specs docdb))
    (unless idst-present-p
      (return-from get-docdb-id-spec-table
        (values nil nil :no-id-spec-table)))
    id-spec-table))

(defun get-docdb-toplevel-attr-table (docdb domain-spec id-spec)
  "Returns the toplevel-attr-table associate with the domain-spec and id-spec"
  (multiple-value-bind (id-spec-table idst-present-p)
      (gethash domain-spec (domain-specs docdb))
    (unless idst-present-p
      (return-from get-docdb-toplevel-attr-table
        (values nil nil :no-domain-table)))
    (multiple-value-bind (toplevel-attr-table tat-present-p)
        (gethash id-spec id-spec-table)
      (unless tat-present-p
        (return-from get-docdb-toplevel-attr-table
          (values nil nil :no-toplevel-attr-table)))
      toplevel-attr-table)))

(defun get-docentry (docdb domain-spec id-spec toplevel-attr)
  "Three values: 1) value or nil, 2) t is present 3) reason or nil."
  ;; NOTE: entries is always present.
  (multiple-value-bind (id-spec-table idst-present-p)
      (gethash domain-spec (domain-specs docdb))
    (unless idst-present-p
      (return-from get-docentry
        (values nil nil :no-domain-spec-table)))
    (multiple-value-bind (toplevel-attr-table tat-present-p)
        (gethash id-spec id-spec-table)
      (unless tat-present-p
        (return-from get-docentry
          (values nil nil :no-toplevel-attr)))
      (gethash toplevel-attr toplevel-attr-table))))

(defun (setf get-docentry) (new-obj docdb domain-spec id-spec toplevel-attr)
  ;; Make hash tables all the way down of need be.
  ;; NOTE: We assume domain-specs is always present.
  (multiple-value-bind (id-spec-table idst-present-p)
      (gethash domain-spec (domain-specs docdb))
    (unless idst-present-p
      (setf id-spec-table
            (setf (gethash domain-spec (domain-specs docdb))
                  (make-hash-table :test #'equal))))
    (multiple-value-bind (toplevel-attr-table tat-present-p)
        (gethash id-spec id-spec-table)
      (unless tat-present-p
        (setf toplevel-attr-table
              (setf (gethash id-spec id-spec-table)
                    (make-hash-table :test #'eql))))
      (setf (gethash toplevel-attr toplevel-attr-table)
            new-obj))))

;; ---------------------------------------------------------------------------

;; A slightly higher level extensible interface suitable for inserting
;; individual toplevel attributes into a docdb.
;;
;; We add specific method specialized on toplevel-attr to handle things
;; like arguments, local index, etc, etc.


(defgeneric insert-toplevel-attribute (docdb domain-spec id-spec attr-tag
                                       setter-p
                                       contents))

(defmethod insert-toplevel-attribute (docdb domain-spec id-spec
                                      (toplevel-attr symbol)
                                      setter-p
                                      contents)
  ;; The default is to just insert the contents directly into the docdb.
  (setf (get-docentry docdb domain-spec id-spec toplevel-attr)
        contents))


(defmethod insert-toplevel-attribute (docdb domain-spec id-spec
                                      (toplevel-attr (eql 'returns))
                                      setter-p
                                      contents)
  ;; This special method creates an index hash table and populates it
  ;; from the contents form.
  (let ((values-array (make-array (length contents))))
    (loop :for (value-symbol . value-content) :in contents
          :for idx :from 0 :by 1
          :do (setf (aref values-array idx) value-content))
    (setf (get-docentry docdb domain-spec id-spec toplevel-attr)
          values-array)))

(defmethod insert-toplevel-attribute (docdb domain-spec id-spec
                                      (toplevel-attr (eql 'index))
                                      setter-p
                                      contents)
  ;; This special method creates an index hash table and populates it
  ;; from the contents form.
  (let ((index (make-hash-table :test #'eq)))
    (loop :for (index-symbol index-value) :in contents
          :do (setf (gethash index-symbol index) index-value))
    (setf (get-docentry docdb domain-spec id-spec toplevel-attr)
          index)))


;; ---------------------------------------------------------------------------

;; Below is debugging code.

;; Lift this for the real rendering code.
(defgeneric dump-docdb-toplevel-attr (docdb strm domain-spec id-spec
                                      toplevel-attr value))

(defmethod dump-docdb-toplevel-attr (docdb strm domain-spec id-spec
                                     (toplevel-attr symbol) value)
  (format strm "   toplevel-attr: ~S -> ~S~%" toplevel-attr value))

(defmethod dump-docdb-toplevel-attr (docdb strm domain-spec id-spec
                                     (toplevel-attr (eql 'index)) value)
  (format strm "   toplevel-attr: ~S [index]:~%" toplevel-attr)
  (maphash (lambda (index-symbol index-value)
             (format strm "    ~S -> ~S~%"
                     index-symbol index-value))
           value))

(defun dump-docdb (docdb &optional (strm t))
  (format strm "Docdb:~%")
  (maphash (lambda (domain-spec id-spec-table)
             (format strm " domain-spec: ~S~%" domain-spec)
             (maphash (lambda (id-spec toplevel-attr-table)
                        (if (consp id-spec)
                            (format strm "  id-spec: (cl:setf ~A:~A)~%"
                                    (package-name
                                     (symbol-package
                                      (second id-spec)))
                                    (symbol-name (second id-spec)))
                            (format strm "  id-spec: ~A:~A~%"
                                    (package-name (symbol-package id-spec))
                                    (symbol-name id-spec)))
                        (maphash (lambda (toplevel-attr value)
                                   (dump-docdb-toplevel-attr
                                    docdb strm domain-spec id-spec
                                    toplevel-attr value))
                                 toplevel-attr-table))
                      id-spec-table))
           (domain-specs docdb)))
