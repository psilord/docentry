(in-package #:docentry)

;; A reflow group consists of a bunch of text to be reflowed between mincol and
;; maxcol.
(defstruct reflow-text (mincol 0) (maxcol 80) (emit-nl t) words)


(defun destructure-tag (form)
  "Take a form like (tag contents) or ((tag args) contents) and return two
values. The first value is the tag and the second value the args, or nil
if no args. If form isn't a tagged form, just return nil nil."
  (if (listp form)
      (let ((maybe-tag (first form)))
        (cond
          ((symbolp maybe-tag)
           (values maybe-tag nil))
          ((listp maybe-tag)
           (if (symbolp (first maybe-tag))
               (values (first maybe-tag) (cdr maybe-tag))
               (error "Can't destructure html-lite tag: ~S" maybe-tag)))
          (t (values nil nil))))
      (values nil nil)))

(defun form-uses-one-of-tags (form &rest tags)
  (multiple-value-bind (maybe-tag form)
      (destructure-tag form)
    (declare (ignore form))
    (member maybe-tag tags)))

;; not used yet, maybe never for thie PoC.
(defparameter *tag-db*
  '((b
     (:content-categories (:flow-content :phrasing-content :palpable-content))
     (:permitted-content (:phrasing-content))
     (:tag-omission ())
     (:permitted-parents (:phrasing-content)))
    (dd
     (:content-categories ())
     (:permitted-content (:flow-content))
     (:tag-omission ((:tag dd) (:tag dt)))
     (:permitted-parents ((:tag dl))) ;; or after a dt, or another dd
     )))

(defgeneric reflow-markup (markup mincol maxcol contents))
(defgeneric render-reflow (markup target reflowed-groups))



;; desc :html DSL parser initially supports:
;; p ul ol dl table tr th td caption br hr h1 h2 h3 h4 h5 h6 b em strong
;; and a couple extras:
;; (url "desc" "link") OR (url "desc" index-symbol-0)
;; (see-also (interesting-symbol (kind &rest args) OR (see-also index-symbol-2)
;; (index
;;  (index-symbol-0 "link")
;;  (index-symbol-1 "link")
;;  (index-symbol-2 (interesting-symbol (kind &rest args)))
;;  (index-symbol-3 (interesting-symbol (kind &rest args)))
;;  ...
;;  )

;; html-lite - y
;; p - y
;; b - y
;; strong - y
;; em - y
;; ul - y
;; ol - y
;; li - y
;; dl - y
;; dt - y
;; dd - y
;;
;; table -
;; caption -
;; thead -
;; colgroup -
;; col -
;; th -
;; tbody -
;; tr -
;; td -
;; tfoot -
;;
;; https://developer.mozilla.org/en-US/docs/Web/HTML/Guides/Content_categories#phrasing_content




;; This code does not take into consideration the legality of potentially
;; nested forms. So, for now, don't write any illegal ones.
(defmethod reflow-markup ((markup (eql :html-lite)) mincol maxcol contents)
  ;; Each reflow text group has an explicit newline after it.
  (let ((reflowable-text nil)
        (reflow-text-groups nil))
    (labels ((chop-and-push (mincol maxcol &key (emit-nl t))
               (when reflowable-text
                 (push (make-reflow-text :mincol mincol
                                         :maxcol maxcol
                                         :emit-nl emit-nl
                                         :words (nreverse reflowable-text))
                       reflow-text-groups)
                 (setf reflowable-text nil)))

             (reflow (mincol maxcol form &key parents (index 1))
               (cond
                 ((listp form)
                  (multiple-value-bind (tag args) (destructure-tag form)
                    (declare (ignore args))
                    (let ((contents (cdr form)))
                      (case tag
                        (b
                         ;; can only contain phrasing content.

                         (loop
                           :for item :in contents
                           :do (if (listp item)
                                   (reflow mincol maxcol item
                                           :parents (cons 'b parents))
                                   (dolist (word (str:words
                                                  (concatenate
                                                   'string "*" item "*")))
                                     (push word reflowable-text)))))

                        (br
                         (chop-and-push mincol maxcol))

                        (dd
                         (loop
                           :for item :in contents
                           :do (cond
                                 ((listp item)
                                  (reflow mincol maxcol item
                                          :parents (cons 'dd parents)))
                                 (t
                                  (dolist (word (str:words item))
                                    (push word reflowable-text)))))
                         (chop-and-push mincol maxcol))

                        (dl
                         (chop-and-push mincol maxcol)
                         (loop
                           :for item :in contents
                           :do
                              (unless (form-uses-one-of-tags item 'dt 'dd)
                                (error "dl must contain only dt, dd tags."))

                              (let* ((offset
                                       (cond
                                         ((form-uses-one-of-tags item 'dt) 2)
                                         ((form-uses-one-of-tags item 'dd) 4)
                                         (t
                                          (error "fixme: dl: Unknown form: ~S"
                                                 item)))))

                                (reflow (+ mincol offset)
                                        maxcol item
                                        :parents (cons 'dl parents)))))

                        (dt
                         (loop
                           :for item :in contents
                           :do (cond
                                 ((listp item)
                                  (reflow mincol maxcol item
                                          :parents (cons 'dt parents)))
                                 (t
                                  (dolist (word (str:words item))
                                    (push word reflowable-text)))))
                         (chop-and-push mincol maxcol))

                        (em
                         ;; can only contain phrasing content.
                         (loop
                           :for item :in contents
                           :do (if (listp item)
                                   (reflow mincol maxcol item
                                           :parents (cons 'em parents))
                                   (dolist (word (str:words
                                                  (concatenate
                                                   'string "_" item "_")))
                                     (push word reflowable-text)))))

                        (hr
                         (when contents
                           (error "HR tag must not have any content!"))
                         (chop-and-push mincol maxcol)
                         (push (format nil "~v@{~A~:*~}" 79 "-")
                               reflowable-text)
                         (chop-and-push 0 80))

                        (html-lite
                         (loop
                           :for item :in contents
                           :do (if (listp item)
                                   (reflow mincol maxcol item
                                           :parents (cons 'body parents))
                                   (dolist (word (str:words item))
                                     (push word reflowable-text))))

                         (chop-and-push mincol maxcol))

                        (p
                         (loop
                           :for item :in contents
                           :do (if (listp item)
                                   (reflow mincol maxcol item
                                           :parents (cons 'p parents))
                                   (dolist (word (str:words item))
                                     (push word reflowable-text))))

                         (chop-and-push mincol maxcol))

                        (ul
                         (chop-and-push mincol maxcol)
                         (loop
                           :for item :in contents
                           :for idx :from index
                           :do
                              (unless (form-uses-one-of-tags item 'li)
                                (error "ul must contain only li tags."))

                              (let* ((prefix "-")
                                     (prefix-size (1+ (length prefix)))
                                     (offset
                                       ;; If we're an ul nested in a li, then
                                       ;; make room for the prefix with less
                                       ;; indentation..
                                       (if (eq (car parents) 'li) 0 2)))

                                (push prefix reflowable-text)

                                (chop-and-push (+ mincol offset) maxcol
                                               :emit-nl nil)

                                (reflow (+ mincol prefix-size offset)
                                        maxcol item
                                        :parents (cons 'ol parents)
                                        :index idx))))

                        (li
                         (loop
                           :for item :in contents
                           :do (cond
                                 ((listp item)
                                  (reflow mincol maxcol item
                                          :parents (cons 'li parents)))
                                 (t
                                  (dolist (word (str:words item))
                                    (push word reflowable-text)))))
                         (chop-and-push mincol maxcol))

                        (ol
                         (chop-and-push mincol maxcol)
                         (loop
                           :for item :in contents
                           :for idx :from index
                           :do
                              (unless (form-uses-one-of-tags item 'li)
                                (error "ol must contain only li tags."))

                              (let* ((prefix (format nil "~D." idx))
                                     (prefix-size (1+ (length prefix)))
                                     (offset
                                       ;; If we're an ol nested in a li, then
                                       ;; make room for the prefix with less
                                       ;; indentation..
                                       (if (eq (car parents) 'li) 0 2)))

                                (push prefix reflowable-text)

                                (chop-and-push (+ mincol offset) maxcol
                                               :emit-nl nil)

                                (reflow (+ mincol prefix-size offset)
                                        maxcol item
                                        :parents (cons 'ol parents)
                                        :index idx))))
                        (strong
                         ;; can only contain phrasing content.
                         (loop
                           :for item :in contents
                           :do (if (listp item)
                                   (reflow mincol maxcol item
                                           :parents (cons 'strong parents))
                                   (dolist (word (str:words
                                                  (concatenate
                                                   'string "_" item "_")))
                                     (push word reflowable-text)))))
                        ))))
                 ((stringp form)
                  (push (make-reflow-text :mincol mincol :maxcol maxcol
                                          :words (str:words form))
                        reflow-text-groups))
                 (t
                  (error "Don't know how to render-form: ~S" form)))))

      (reflow mincol maxcol contents)

      (chop-and-push mincol maxcol)
      (let ((reflowed-groups (nreverse reflow-text-groups)))
        reflowed-groups))))

;; TODO: Fix below to manditorily hyphenate things that are too-long to fit
;; into the space allotted. Like if I tried to shove "california." into
;; a 6 column width space it should turn into:
;;
;; "calif-"
;; "ornia."
(defmethod render-markup ((markup (eql :html-lite))
                          (target (eql :text))
                          reflowed-groups)
  (loop
    :with previous-reflow-group = nil
    :with considered-previous-reflow-group-nl = nil
    :for reflow-group :in reflowed-groups
    :do (let* ((mincol (reflow-text-mincol reflow-group))
               (maxcol (reflow-text-maxcol reflow-group))
               (emit-nl (reflow-text-emit-nl reflow-group))
               (words (reflow-text-words reflow-group)))
          ;; Reflow the text word by word, keeping track of when, and
          ;; how, we need to print out whitespace prefixes for the
          ;; mincol/maxcol box the words fit into.
          (loop
            :with curpos = mincol
            :with first-word-in-line-p = t
            :for word-head :on words
            :for word = (car word-head)
            :do ;; this body is nasty, but PoC.
                (when (>= (+ curpos (length word)) maxcol)
                  (format t "~%")
                  (setf curpos mincol
                        first-word-in-line-p t))

                (when first-word-in-line-p
                  (cond
                    ((and previous-reflow-group
                          (not considered-previous-reflow-group-nl)
                          (not (reflow-text-emit-nl previous-reflow-group)))
                     (format t " ")
                     (setf considered-previous-reflow-group-nl t))
                    (t
                     (format t "~v@{~A~:*~}" mincol " ")))

                  ;; we processed this condition, so turn it off.
                  (setf first-word-in-line-p nil))

                (format t "~A" word)

                (if (cdr word-head)
                    (progn
                      (format t " ")
                      (incf curpos (1+ (length word))))
                    (incf curpos (length word))))

          (when emit-nl
            (format t "~%"))

          (setf previous-reflow-group reflow-group
                considered-previous-reflow-group-nl nil))))


(defun rr-markup-test ()
  (let* ((html-lite-form
           '(html-lite
             (hr)
             (p "This is a" (b "much longer")
              "sentence than it" (em "needs") "to be.")
             (ul
              (li (p "This is the first item.")
               (p "Cut into two paragrsphs."))
              (li "The second item.")
              (li "The third item." ;; notice careful and recommended nesting
               (ul
                (li (b "A") "nested list")
                (li "with " (b "four") " entries")
                (li "in it.")
                (li "This entry has a br =>" (br) "<= it.")))
              (li "The last entry."))
             (hr)
             (ol
              (li "This is")
              (li "an" (strong "ordered"))
              (li "list of things" ;; notice the careful and recommended nesting
               (ol
                (li (b "that can") "also")
                (li "nest like this")))
              (li "neat huh?")
              (li "This last element that is pretty long and =>"
               (br) "<= has two =>" (br)  " <= br tags in it."))
             (hr)
             (p "Back to a" (b "normal") "paragraph =>" (br) "<= here.")
             (hr)
             (p "Here is a use of a definition list:")
             (dl
              (dt "Tree")
              (dd "A living thing that grows out of the ground.")

              (dt "House")
              (dd "An enclosed dwelling where people live.")

              (dt "Bird")
              (dd "An animal that flys and lives in trees."))))

         (reflowed-text (reflow-markup :html-lite 0 80 html-lite-form)))

    (format t "Original contents:~%")
    (format t "~S~%~%" html-lite-form)

    ;; (format t "reflowed-text(s):~%~S~%" reflowed-text)
    ;; (format t "~%The actual rendering to ASCII:~%~%")

    (render-markup :html-lite :text reflowed-text)))
