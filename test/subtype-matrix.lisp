;;;; subtype-matrix.lisp — the ItemType subtype judgment's truth table.
;;;;
;;;; Declared-domain-tables item 5, first of its three judgments
;;;; (docs/typing-rung-scope.md §29): matches / SUBTYPE / coerce.
;;;; Unlike B.2's comparison operators (compare-table.lisp), XPath
;;;; 3.1 §2.5.6.2 is a LITERAL spec enumeration rather than something
;;;; needing Saxon to arbitrate an ambiguous edge — the cells below
;;;; are TRANSCRIBED from the spec text, not empirically probed. That
;;;; is the "nearly all DERIVED from the spec's ~25 rules" §29
;;;; measured, made concrete as data.
;;;;
;;;; Same shape as compare-matrix.lisp otherwise: predict every cell
;;;; from the transcription, then CHECK the live engine against it.
;;;; src/types/subtype-table.lisp is imported, not re-declared — the
;;;; naming rung's founding lesson (one transcription, or two that
;;;; drift) applies here exactly as it did to B.2.
;;;;
;;;; Two layers of cell, because the judgment has two:
;;;;   KIND    — is family A even related to family B at all
;;;;             (256 cells: every declared kind x every declared kind,
;;;;             via ONE bare representative per kind — this is what
;;;;             +ITEM-KIND-SUPERTYPE+ itself asserts, so these cells
;;;;             also double as that table's own agreement check)
;;;;   REFINE  — within a matching kind, do these two PARAMETERIZED
;;;;             instances relate (element name/type/nillable, map
;;;;             K/V variance, array ST variance, document-node
;;;;             nesting, atomic delegation, function variance,
;;;;             processing-instruction/schema-element/schema-
;;;;             attribute names)

(defpackage #:subtype-matrix
  (:use #:cl)
  (:local-nicknames (#:xt #:cl-xml-vocabularies/types)
                    (#:xeval #:cl-xml-vocabularies/eval))
  (:export #:check #:report))

(in-package #:subtype-matrix)

;;; ===================================================================
;;; One bare representative ItemType IR per declared kind
;;; ===================================================================

(defparameter *kind-representative*
  '((:item                   . (:kind-test :item))
    (:node                   . (:kind-test :node))
    ;; XPath 4.0's xnode() (2026-10-15, J2b)
    (:xnode                  . (:kind-test :xnode))
    ;; …and jnode() (J2c)
    (:jnode                  . (:jnode-type :* nil))
    (:document-node          . (:kind-test :document-node))
    (:element                . (:kind-test :element))
    (:attribute              . (:kind-test :attribute))
    (:text                   . (:kind-test :text))
    (:comment                . (:kind-test :comment))
    (:processing-instruction . (:kind-test :processing-instruction))
    (:namespace-node         . (:kind-test :namespace-node))
    (:schema-element         . (:kind-test :schema-element ("x")))
    (:schema-attribute       . (:kind-test :schema-attribute ("x")))
    (:function               . (:function-test :wildcard))
    (:map                    . (:map-test))
    (:array                  . (:array-test))
    (:atomic-type            . (:atomic-type nil "integer"))
    (:empty-sequence         . (:kind-test :empty-sequence)))
  "One representative ItemType IR per kind XT:ALL-ITEM-KINDS names.
   SCHEMA-ELEMENT/SCHEMA-ATTRIBUTE have no bare (nameless) production
   in the grammar, so their representative carries a name — harmless
   for the KIND-level question, since the kind-pair cells below never
   compare two DIFFERENT schema-element names against each other.")

(defun kind-pair-cells ()
  "256 cells: every declared kind x every declared kind, bare
   representatives, predicted from XT:KIND-SUBTYPE-P called on the
   KEYWORDS directly. CHECK then asks ITEM-TYPE-SUBTYPE-P the same
   question from the IR representative — a genuine integration check,
   not a tautology: the prediction and the answer take two DIFFERENT
   paths to the kind label (mine from XT:ALL-ITEM-KINDS' keyword
   list, the engine's from ITEM-TYPE-KIND re-deriving the kind from
   the representative's parsed shape), so a misclassifying
   ITEM-TYPE-KIND arm, or a *KIND-REPRESENTATIVE* entry that does not
   actually parse to the kind it is filed under, shows up as a cell
   disagreement rather than passing silently."
  (let ((kinds (xt:all-item-kinds)))
    (loop for ka in kinds
          append (loop for kb in kinds
                       collect (list (format nil "kind ~a <: ~a" ka kb)
                                     (cdr (assoc ka *kind-representative*))
                                     (cdr (assoc kb *kind-representative*))
                                     (xt:kind-subtype-p ka kb))))))

;;; ===================================================================
;;; Refinement cells — same kind, different parameterization
;;; ===================================================================

(defparameter *refinement-cells*
  (list
   ;; element() / attribute(): name, type, nillable
   (list "element(x)<:element(x)"          '(:kind-test :element "x") '(:kind-test :element "x") t)
   (list "element(x)<:element(y)"          '(:kind-test :element "x") '(:kind-test :element "y") nil)
   (list "element(x)<:element(*)"          '(:kind-test :element "x") '(:kind-test :element *) t)
   (list "element(*)<:element(x)"          '(:kind-test :element *) '(:kind-test :element "x") nil)
   (list "element(x)<:element()"           '(:kind-test :element "x") '(:kind-test :element) t)
   (list "element()<:element(x)"           '(:kind-test :element) '(:kind-test :element "x") nil)
   (list "element(x,T)<:element(x,T)"      '(:kind-test :element "x" "xs:integer") '(:kind-test :element "x" "xs:integer") t)
   (list "element(x,T1)<:element(x,T2)"    '(:kind-test :element "x" "xs:integer") '(:kind-test :element "x" "xs:string") nil)
   (list "element(x,T)<:element(x)"        '(:kind-test :element "x" "xs:integer") '(:kind-test :element "x") t)
   (list "element(x)<:element(x,T)"        '(:kind-test :element "x") '(:kind-test :element "x" "xs:integer") nil)
   (list "element(x,T)<:element(x,T,?)"    '(:kind-test :element "x" "xs:integer") '(:kind-test :element "x" "xs:integer" :nillable) t)
   (list "element(x,T,?)<:element(x,T)"    '(:kind-test :element "x" "xs:integer" :nillable) '(:kind-test :element "x" "xs:integer") nil)
   (list "attribute(x)<:attribute(x)"      '(:kind-test :attribute "x") '(:kind-test :attribute "x") t)
   (list "attribute(x)<:attribute(y)"      '(:kind-test :attribute "x") '(:kind-test :attribute "y") nil)
   ;; processing-instruction() / schema-element() / schema-attribute(): name only
   (list "pi(x)<:pi(x)"                    '(:kind-test :processing-instruction "x") '(:kind-test :processing-instruction "x") t)
   (list "pi(x)<:pi(y)"                    '(:kind-test :processing-instruction "x") '(:kind-test :processing-instruction "y") nil)
   (list "pi(x)<:pi()"                     '(:kind-test :processing-instruction "x") '(:kind-test :processing-instruction) t)
   (list "schema-element(x)<:schema-element(x)" '(:kind-test :schema-element ("x")) '(:kind-test :schema-element ("x")) t)
   (list "schema-element(x)<:schema-element(y)" '(:kind-test :schema-element ("x")) '(:kind-test :schema-element ("y")) nil)
   ;; document-node([inner]): recursive, finite type-AST depth
   (list "doc-node(elt(x))<:doc-node(elt(x))" '(:kind-test :document-node (:kind-test :element "x")) '(:kind-test :document-node (:kind-test :element "x")) t)
   (list "doc-node(elt(x))<:doc-node(elt(y))" '(:kind-test :document-node (:kind-test :element "x")) '(:kind-test :document-node (:kind-test :element "y")) nil)
   (list "doc-node(elt(x))<:doc-node()"       '(:kind-test :document-node (:kind-test :element "x")) '(:kind-test :document-node) t)
   (list "doc-node()<:doc-node(elt(x))"       '(:kind-test :document-node) '(:kind-test :document-node (:kind-test :element "x")) nil)
   ;; map(K,V): covariant in BOTH
   (list "map(int,str)<:map(dec,str)"      '(:map-test (:atomic-type nil "integer") (:seq-type (:atomic-type nil "string") nil))
                                             '(:map-test (:atomic-type nil "decimal") (:seq-type (:atomic-type nil "string") nil)) t)
   (list "map(dec,str)<:map(int,str)"      '(:map-test (:atomic-type nil "decimal") (:seq-type (:atomic-type nil "string") nil))
                                             '(:map-test (:atomic-type nil "integer") (:seq-type (:atomic-type nil "string") nil)) nil)
   (list "map(int,str)<:map(*)"            '(:map-test (:atomic-type nil "integer") (:seq-type (:atomic-type nil "string") nil)) '(:map-test) t)
   (list "map(*)<:map(int,str)"            '(:map-test) '(:map-test (:atomic-type nil "integer") (:seq-type (:atomic-type nil "string") nil)) nil)
   ;; array(ST): covariant
   (list "array(int)<:array(dec)"          '(:array-test (:seq-type (:atomic-type nil "integer") nil)) '(:array-test (:seq-type (:atomic-type nil "decimal") nil)) t)
   (list "array(dec)<:array(int)"          '(:array-test (:seq-type (:atomic-type nil "decimal") nil)) '(:array-test (:seq-type (:atomic-type nil "integer") nil)) nil)
   (list "array(int)<:array(*)"            '(:array-test (:seq-type (:atomic-type nil "integer") nil)) '(:array-test) t)
   ;; atomic-type: delegates entirely to the existing spine
   (list "xs:integer<:xs:decimal"          '(:atomic-type nil "integer") '(:atomic-type nil "decimal") t)
   (list "xs:decimal<:xs:integer"          '(:atomic-type nil "decimal") '(:atomic-type nil "integer") nil)
   (list "xs:yearMonthDuration<:xs:duration" '(:atomic-type nil "yearMonthDuration") '(:atomic-type nil "duration") t)
   (list "xs:duration<:xs:yearMonthDuration" '(:atomic-type nil "duration") '(:atomic-type nil "yearMonthDuration") nil)
   ;; function(P...) as R: covariant return, contravariant params —
   ;; unchanged logic, exercised here so the matrix does not silently
   ;; skip the one kind whose refinement rule ISN'T new this build.
   (list "fn(elt)asint<:fn(item)asint"
         '(:function-test ((:seq-type (:kind-test :element) nil)) (:seq-type (:atomic-type nil "integer") nil))
         '(:function-test ((:seq-type (:kind-test :item) nil)) (:seq-type (:atomic-type nil "integer") nil)) nil)
   (list "fn(item)asint<:fn(elt)asint"
         '(:function-test ((:seq-type (:kind-test :item) nil)) (:seq-type (:atomic-type nil "integer") nil))
         '(:function-test ((:seq-type (:kind-test :element) nil)) (:seq-type (:atomic-type nil "integer") nil)) t))
  "Explicit (id A B expected) triples for same-kind REFINEMENT — the
   rule XT:KIND-SUBTYPE-P cannot see, since it only knows kinds match.
   Each pair transcribed directly from §2.5.6.2's text for that kind.")

;;; ===================================================================
;;; Value-level regression net — item 26, run through the FULL path
;;; (a runtime value -> XPATH-TYPE-OF -> the atomic keyword this
;;; table's :atomic-type delegation then judges), not just the static
;;; IR the two cell lists above exercise.
;;; ===================================================================

(defparameter *value-level-cells*
  '(("item26: yMD(P0Y) instance of yMD" "xs:yearMonthDuration('P0Y') instance of xs:yearMonthDuration" :true)
    ("item26: yMD(P0Y) instance of dTD" "xs:yearMonthDuration('P0Y') instance of xs:dayTimeDuration" :false)
    ("item26: duration(PT0S) instance of dTD" "xs:duration('PT0S') instance of xs:dayTimeDuration" :false)
    ("item26: dTD(PT0S) instance of dTD" "xs:dayTimeDuration('PT0S') instance of xs:dayTimeDuration" :true)
    ("map self instance of map(*)" "map{'a':1} instance of map(*)" :true)
    ("array self instance of array(xs:integer)" "[1,2,3] instance of array(xs:integer)" :true)
    ("array wrong-type instance of array(xs:string)" "[1,2,3] instance of array(xs:string)" :false))
  "(id expr expected) — Saxon-EE-arbitrated for the item-26 trio
   (docs/typing-rung-scope.md item 26); the rest follow directly from
   the map/array grammar this build wires through CHECK-ITEM-TYPE.")

(defun check (&key verbose)
  "(values PASS FAIL)."
  (let ((pass 0) (fail 0) (samples nil))
    (flet ((sample (&rest r) (when (< (length samples) 12) (push r samples))))
      (dolist (c (kind-pair-cells))
        (destructuring-bind (id a b expected) c
          (if (eq (and (funcall (find-symbol "ITEM-TYPE-SUBTYPE-P" "CL-XML-VOCABULARIES/EVAL") a b) t)
                   (and expected t))
              (incf pass)
              (progn (incf fail) (sample id :KIND-CELL :want expected)))))
      (dolist (c *refinement-cells*)
        (destructuring-bind (id a b expected) c
          (if (eq (and (funcall (find-symbol "ITEM-TYPE-SUBTYPE-P" "CL-XML-VOCABULARIES/EVAL") a b) t)
                   (and expected t))
              (incf pass)
              (progn (incf fail) (sample id :REFINEMENT-CELL :want expected)))))
      (dolist (c *value-level-cells*)
        (destructuring-bind (id expr expected) c
          (let ((got (handler-case (xeval:evaluate-xpath expr) (error () :error))))
            (if (eq got expected)
                (incf pass)
                (progn (incf fail) (sample id :VALUE-CELL :want expected :got got)))))))
    (when verbose
      (format t "~&~%  ---- subtype matrix (§2.5.6.2, transcribed) ----~%")
      (format t "  ~d kind-pair cells + ~d refinement cells + ~d value-level cells~%"
              (length (kind-pair-cells)) (length *refinement-cells*) (length *value-level-cells*))
      (format t "  ~d pass, ~d fail~%" pass fail)
      (dolist (s (reverse samples)) (format t "    ~s~%" s)))
    (values pass fail)))

(defun report ()
  (check :verbose t))
