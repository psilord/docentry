(in-package #:docentry)

;; just a test one for now.
(defmethod toplevel-schema ((schema-name (eql :default)))
  '(docentry synopsis returns description))

(defmethod reflow-docentry-toplevel-attr ((target (eql :text))
                                          docdb mincol maxcol domain-spec
                                          id-spec (toplevel-attr symbol))
  (let ((reflowed-chunks
          (loop :for chunk
                  :in (get-docentry docdb domain-spec id-spec toplevel-attr)
                :append (reflow-markup :html-lite mincol maxcol chunk))))
    reflowed-chunks))

(defmethod reflow-docentry-toplevel-attr ((target (eql :text))
                                          docdb mincol maxcol domain-spec
                                          id-spec
                                          (toplevel-attr (eql 'returns)))
  ;; TODO: This kinda dodgy because it doesn't take into consideration
  ;; the markup language or the fact there could be an (html-lite ...)
  ;; form for the content. So, think about how to discover what markup
  ;; language was used, then how to wrap it properly in more of that
  ;; markup language, and specific to that markup language.
  (let* ((values-array (get-docentry docdb domain-spec id-spec toplevel-attr))
         (prefixed-content
           `((p ,(format nil "The function returns ~A values."
                         (length values-array)))
             (dl
              ,@(loop :for idx :from 0 :below (length values-array)
                      :for value-str = (format nil "Value ~A" idx)
                      :append `((dt ,value-str)
                                (dd ,@(aref values-array idx)))))))
         (reflowed-chunks
           (loop :for chunk
                   :in prefixed-content
                 :append (reflow-markup :html-lite mincol maxcol chunk))))
    reflowed-chunks))



;; TODO: Propagate a stream through here to render it to somewhere else.
(defmethod render-docentry ((target (eql :text)) docdb
                            mincol maxcol domain-spec id-spec
                            toplevel-attr-schema)

  ;; TODO: Fix this to use the reflow and render mechanism instead of
  ;; hard coding the toplevel attr headers.
  (loop
    :for tl-attr :in toplevel-attr-schema
    :do (cond
          ((eq tl-attr 'docentry)
           (format t "~V@{~A~:*~}" mincol " ")
           (format t "DOCENTRY~%")
           (format t "~V@{~A~:*~}" (+ mincol 2) " ")
           (format t "~S ~S~%" id-spec domain-spec))
          (t
           (format t "~V@{~A~:*~}" mincol " ")
           (format t "~S~%" tl-attr)))

        (render-markup :html-lite target
                       (reflow-docentry-toplevel-attr
                        target docdb (+ mincol 2) maxcol domain-spec
                        id-spec tl-attr))
        (format t "~%")))
