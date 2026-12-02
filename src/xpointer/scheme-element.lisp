;;;; scheme-element.lisp — XPointer element() scheme (W3C Rec 2003).
;;;;
;;;; Three forms:
;;;;
;;;;   element(NCNAME)        — shorthand: first element with that ID
;;;;   element(/n1/n2/...)    — child-position path from document root
;;;;   element(NCNAME/n1/n2)  — combined: ID lookup, then position path
;;;;
;;;; Position numbers are 1-based among ELEMENT children only
;;;; (whitespace text nodes and processing instructions are skipped).
;;;;
;;;; Example: element(/1/3/2) means "the 2nd element child of the
;;;; 3rd element child of the document element."

(in-package #:cl-xml-vocabularies/xpointer)

(defun parse-element-scheme-body (body)
  "Parse an element-scheme body string into (anchor . positions) where
   ANCHOR is :root (for leading /) or an NCName string (for an ID
   anchor), and POSITIONS is a list of 1-based integers.

   Examples:
     'foo'        → ('foo'  . NIL)
     '/1/2'       → (:root  . (1 2))
     'foo/2/3'    → ('foo' . (2 3))"
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) body)))
    (cond
      ((zerop (length s))
       (xpointer-syntax-error "empty element() body"))
      ((char= (char s 0) #\/)
       (cons :root (parse-element-positions (subseq s 1))))
      (t
       (let ((slash (position #\/ s)))
         (cond
           (slash
            (let ((name (subseq s 0 slash))
                  (rest (subseq s (1+ slash))))
              (unless (shorthand-pointer-p name)
                (xpointer-syntax-error
                  "element() anchor ~S is not a valid NCName" name))
              (cons name (parse-element-positions rest))))
           (t
            (unless (shorthand-pointer-p s)
              (xpointer-syntax-error
                "element() anchor ~S is not a valid NCName" s))
            (cons s nil))))))))

(defun parse-element-positions (s)
  "Parse '1/2/3' into (1 2 3). Raises if any segment is non-numeric
   or non-positive."
  (let ((parts (split-on-slash s)))
    (mapcar
      (lambda (part)
        (let ((n (parse-integer part :junk-allowed t)))
          (unless (and n (plusp n))
            (xpointer-syntax-error
              "element() position ~S must be a positive integer" part))
          n))
      parts)))

(defun split-on-slash (s)
  "Split S on '/'. Empty trailing segment is an error."
  (loop with len = (length s)
        for start = 0 then (1+ end)
        for end = (position #\/ s :start start)
        collect (subseq s start (or end len))
        while end))

(defun nth-element-child (parent n)
  "Return the Nth element child of PARENT (1-based). NIL if out of
   range. Non-element children are skipped, per the element() scheme."
  (let ((count 0))
    (dolist (c (dom:child-nodes parent))
      (when (eq (dom:node-type c) :element)
        (incf count)
        (when (= count n)
          (return-from nth-element-child c))))
    nil))

(defun resolve-element-scheme (body doc-root)
  "Resolve an element() scheme body against DOC-ROOT (the document
   element). Returns the located element or NIL."
  (destructuring-bind (anchor . positions) (parse-element-scheme-body body)
    (let ((start (cond
                   ((eq anchor :root)
                    ;; Position path is rooted at the document element.
                    ;; First position selects an element child of the
                    ;; document; conventionally /1 IS the document
                    ;; element itself, so we pop one level: positions
                    ;; (1 2) ⇒ root, then 2nd element child.
                    (cond
                      ((and positions (= (first positions) 1))
                       (setf positions (rest positions))
                       doc-root)
                      (t nil)))
                   (t (find-element-by-id doc-root anchor)))))
      (cond
        ((null start) nil)
        ((null positions) start)
        (t (loop for n in positions
                 for cur = start then next
                 for next = (and cur (nth-element-child cur n))
                 unless next return nil
                 finally (return next)))))))
