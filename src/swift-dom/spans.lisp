;;;; spans.lisp — where an edit goes in a Swift file's text. The rules,
;;;; once; SwiftSpans.swift is their port, line for line.
;;;;
;;;; An edit is a SPLICE (FROM TO INSERT): the characters [FROM, TO) of the
;;;; text becoming INSERT. A node's range is its tokens' extent, trivia
;;;; excluded (@start/@end).
;;;;
;;;; How a node sits among its siblings decides the separator — its
;;;; PARENT's kind:
;;;;   - a LINE list (statements, members, switch cases): siblings stand on
;;;;     lines of their own, at the node's indentation; at top level a
;;;;     blank line apart. A node owns the comment lines directly above it
;;;;     (a doc comment), so an insert before it goes above them and a
;;;;     delete takes them. A node that shares its line (`{ a }`, `a; b`)
;;;;     is separated by `; ` instead.
;;;;   - a COMMA list (arguments, parameters, elements, …): `, `, or, when
;;;;     the node starts its line, a comma and a new line at its
;;;;     indentation. The node's own trailing comma is part of its range.
;;;;   - anything else (modifiers, attributes, …): a space.

(in-package #:cl-xml-vocabularies/swift-dom)

(defstruct (splice (:constructor make-splice (from to insert))) from to insert)

(defparameter +line-lists+
  '("codeBlockItemList" "memberBlockItemList" "switchCaseList")
  "Collections whose elements stand on lines of their own.")

(defparameter +comma-lists+
  '("labeledExprList" "functionParameterList" "closureParameterList"
    "closureShorthandParameterList" "enumCaseParameterList" "arrayElementList"
    "dictionaryElementList" "genericArgumentList" "genericParameterList"
    "genericRequirementList" "inheritedTypeList" "enumCaseElementList"
    "patternBindingList" "tupleTypeElementList" "tuplePatternElementList"
    "conditionElementList" "switchCaseItemList" "catchItemList"
    "closureCaptureList" "availabilityArgumentList" "primaryAssociatedTypeList"
    "yieldedExpressionList" "differentiabilityArgumentList")
  "Collections whose elements carry a trailing comma.")

(defun %blank-p (c) (member c '(#\Space #\Tab)))

(defun %line-start (text i)
  (let ((j i))
    (loop while (and (> j 0) (char/= (char text (1- j)) #\Newline)) do (decf j))
    j))

(defun %eol (text i)
  "The index of the newline at or after I, or the text's length."
  (or (position #\Newline text :start i) (length text)))

(defun %content-end (text i)
  "Where the line at I ends, before its CR LF or LF."
  (let ((e (%eol text i)))
    (if (and (> e i) (char= (char text (1- e)) #\Return)) (1- e) e)))

(defun %newline (text)
  "The file's line end: CRLF when its first line ends so, else LF."
  (let ((k (position #\Newline text)))
    (if (and k (> k 0) (char= (char text (1- k)) #\Return))
        (coerce '(#\Return #\Newline) 'string)
        (string #\Newline))))

(defun %first-on-line-p (text i)
  (loop for k from (%line-start text i) below i always (%blank-p (char text k))))

(defun %indent (text i)
  "The blanks before I on its line, when only blanks are; else empty."
  (if (%first-on-line-p text i) (subseq text (%line-start text i) i) ""))

(defun %trim (s) (string-trim '(#\Space #\Tab #\Return) s))

(defun %prefix-p (prefix s) (and (>= (length s) (length prefix)) (string= prefix s :end2 (length prefix))))

(defun %alone-on-line-p (s i)
  "I starts its line and nothing but blanks or a // comment follows it there."
  (let* ((text (snapshot-text s)) (re (elt-end s i))
         (rest (%trim (subseq text re (%content-end text re)))))
    (and (%first-on-line-p text (elt-start s i))
         (or (string= rest "") (%prefix-p "//" rest)))))

(defun %previous-token-end (s i)
  "The end of the last token before I's start, or 0."
  (let ((rs (elt-start s i)) (best 0))
    (loop for k below (snapshot-count s)
          when (and (elt-token-p s k) (<= (elt-end s k) rs) (< (elt-start s k) rs))
            do (setf best (max best (elt-end s k))))
    best))

(defun %owned-start (s i)
  "Where the lines I owns begin: its own line's start, or above it the
   comment lines directly over it (no blank line between), never reaching
   back past the previous token. I must start its line; else its start."
  (let* ((text (snapshot-text s)) (rs (elt-start s i)))
    (if (not (%first-on-line-p text rs))
        rs
        (let ((floor (%previous-token-end s i))
              (at (%line-start text rs)))
          (loop
            (when (zerop at) (return at))
            (let* ((ps (%line-start text (1- at)))
                   (line (%trim (subseq text ps (1- at)))))
              (if (and (>= ps floor)
                       (or (%prefix-p "//" line) (%prefix-p "/*" line)
                           (%prefix-p "*" line)))
                  (setf at ps)
                  (return at))))))))

(defun %parent-kind (s i)
  (let ((p (elt-parent s i))) (if (>= p 0) (elt-kind s p) "")))

(defun %top-level-p (s i)
  "I is an element of the file's statement list."
  (let ((p (elt-parent s i)))
    (and (>= p 0) (let ((pp (elt-parent s p))) (eql pp 0)))))

(defun %trailing-comma (s i)
  "I's own trailing comma token, when its last child is one."
  (let ((last (car (last (elt-children s i)))))
    (and last (elt-token-p s last) (equal (elt-attr s last "kind") "comma") last)))

(defun %siblings (s i)
  (let ((p (elt-parent s i))) (if (>= p 0) (elt-syntax-children s p) (list i))))

(defun %joined (&rest parts) (apply #'concatenate 'string parts))

(defun sibling-of (s i)
  "The node an insert beside I or a delete of I acts on: I, or the
   outermost ancestor that is an ELEMENT of a collection and is I with at
   most its trailing comma — `func' lifts to its statement `item', an
   argument's expression to its `argument'. Never the file element."
  (let ((at i))
    (loop
      (let ((p (elt-parent s at)))
        (when (or (< p 0) (%list-kind-p (elt-kind s p))) (return at))
        (let ((comma (%trailing-comma s p)))
          (if (and (> p 0)
                   (= (elt-start s p) (elt-start s i))
                   (or (= (elt-end s p) (elt-end s i))
                       (and comma (= (elt-start s comma) (elt-end s i)))))
              (setf at p)
              (return at)))))
    (let ((p (elt-parent s at)))
      (if (and (>= p 0) (%list-kind-p (elt-kind s p))) at i))))

(defun span-splice (s op i content)
  "The splice OP (:replace :insert-before :insert-after :delete) at element
   I makes, CONTENT inserted or put in place."
  (let* ((text (snapshot-text s)) (n (length text))
         (rs (elt-start s i)) (re (elt-end s i))
         (kind (%parent-kind s i)) (nl (%newline text))
         (indent (%indent text rs)))
    (ecase op
      (:replace (make-splice rs re content))
      ((:insert-before :insert-after :delete)
       (cond
         ((member kind +line-lists+ :test #'string=)
          (if (%alone-on-line-p s i)
              (let ((gap (if (%top-level-p s i) nl "")))
                (ecase op
                  (:insert-before
                   (let ((at (%owned-start s i)))
                     (make-splice at at (%joined indent content nl gap))))
                  (:insert-after
                   (let ((at (%content-end text re)))
                     (make-splice at at (%joined nl gap indent content))))
                  (:delete
                   (let* ((from (%owned-start s i))
                          (to (min n (1+ (%eol text re)))))
                     (when (%top-level-p s i)
                       ;; and the blank lines after it
                       (loop while (and (< to n)
                                        (string= (%trim (subseq text to (%content-end text to))) "")
                                        (< (%eol text to) n))
                             do (setf to (1+ (%eol text to)))))
                     (make-splice from to "")))))
              (ecase op
                (:insert-before (make-splice rs rs (%joined content "; ")))
                (:insert-after (make-splice re re (%joined "; " content)))
                (:delete
                 (let ((to re))
                   (loop while (and (< to n) (%blank-p (char text to))) do (incf to))
                   (when (and (< to n) (char= (char text to) #\;))
                     (incf to)
                     (loop while (and (< to n) (%blank-p (char text to))) do (incf to)))
                   (make-splice rs to ""))))))
         ((member kind +comma-lists+ :test #'string=)
          (let ((comma (%trailing-comma s i))
                (own-line (%first-on-line-p text rs)))
            (ecase op
              (:insert-before
               (make-splice rs rs (if own-line
                                      (%joined content "," nl indent)
                                      (%joined content ", "))))
              (:insert-after
               (cond ((and own-line comma)
                      (let ((at (elt-end s comma)))
                        (make-splice at at (%joined nl indent content ","))))
                     (own-line (make-splice re re (%joined "," nl indent content)))
                     (t (let ((at (if comma (elt-start s comma) re)))
                          (make-splice at at (%joined ", " content))))))
              (:delete
               (let* ((sibs (%siblings s i))
                      (next (second (member i sibs)))
                      (prev (car (last (ldiff sibs (member i sibs))))))
                 (cond ((and comma next) (make-splice rs (elt-start s next) ""))
                       (comma (make-splice rs (elt-end s comma) ""))
                       ((and prev (%trailing-comma s prev))
                        (make-splice (elt-start s (%trailing-comma s prev)) re ""))
                       (t (make-splice rs re ""))))))))
         (t
          (ecase op
            (:insert-before (make-splice rs rs (%joined content " ")))
            (:insert-after (make-splice re re (%joined " " content)))
            (:delete
             (let ((to re))
               (loop while (and (< to n) (%blank-p (char text to))) do (incf to))
               (if (> to re)
                   (make-splice rs to "")
                   (let ((from rs))
                     (loop while (and (> from 0) (%blank-p (char text (1- from)))) do (decf from))
                     (make-splice from re ""))))))))))))

;;; ------------------------------------------------------------------
;;; append's collection

(defparameter +not-appendable-lists+ '("attributeList" "declModifierList")
  "Lists a node carries that `append' to it never means.")

(defun %list-kind-p (kind)
  (let ((n (length kind))) (and (> n 4) (string= "List" kind :start2 (- n 4)))))

(defun resolve-list (s i)
  "The collection `append' to I adds to: I itself when it is one, else its
   first child collection (not its attributes or modifiers), else that of
   its member block, code block or accessor block; or NIL."
  (cond ((and (not (elt-token-p s i)) (not (elt-comment-p s i)) (%list-kind-p (elt-kind s i))) i)
        (t
         (or (find-if (lambda (k)
                        (and (%list-kind-p (elt-kind s k))
                             (not (member (elt-kind s k) +not-appendable-lists+ :test #'string=))))
                      (elt-syntax-children s i))
             (let ((block (find-if (lambda (k)
                                     (member (elt-kind s k) '("memberBlock" "codeBlock" "accessorBlock")
                                             :test #'string=))
                                   (elt-syntax-children s i))))
               (and block (resolve-list s block)))))))

(defun append-splice (s list content)
  "The splice that appends CONTENT to the EMPTY collection LIST, or NIL:
   between braces on a line of its own, one level in; inside parens or
   brackets as it stands; at the start of an empty file."
  (let* ((text (snapshot-text s)) (nl (%newline text))
         (p (elt-parent s list))
         (sibs (if (>= p 0) (elt-children s p) '()))
         (pos (position list sibs))
         (left (and pos (plusp pos) (nth (1- pos) sibs)))
         (right (and pos (nth (1+ pos) sibs)))
         (lk (and left (elt-token-p s left) (elt-attr s left "kind")))
         (rk (and right (elt-token-p s right) (elt-attr s right "kind"))))
    (cond ((and (equal lk "leftBrace") (equal rk "rightBrace"))
           (let* ((ls (%line-start text (elt-start s left)))
                  (base (let ((k ls))
                          (loop while (and (< k (length text)) (%blank-p (char text k))) do (incf k))
                          (subseq text ls k))))
             (make-splice (elt-end s left) (elt-start s right)
                          (%joined nl base "    " content nl base))))
          ((member lk '("leftParen" "leftSquare") :test #'equal)
           (make-splice (elt-end s left) (elt-end s left) content))
          ((eql p 0)
           (make-splice 0 0 (%joined content nl)))
          (t nil))))
