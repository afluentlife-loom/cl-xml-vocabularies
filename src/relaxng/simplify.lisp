;;;; src/relaxng/simplify.lisp — a full-syntax RELAX NG schema to the simple
;;;; pattern graph patterns.lisp validates against: RELAX NG §4
;;;; (Simplification) and §7 (Restrictions), with §3 (Full syntax) enforced
;;;; on the way in.
;;;;
;;;; Pipeline: the DOM is PARSED into an intermediate tree (IR) that already
;;;; carries each element's inherited ns / datatypeLibrary / base (§4.3,
;;;; §4.5, §4.9) and has §4.1 (annotations), §4.2 (whitespace), §4.8, §4.10
;;;; (names), §4.11 (div), §4.12-4.15 (arity, mixed, optional, zeroOrMore)
;;;; applied; §4.6/§4.7 load external schemas through *RESOLVER*; then §4.16
;;;; (constraints), §4.17 (combine), §4.18 (grammar), §4.19 (define/ref),
;;;; §4.20-4.21 (notAllowed, empty) and §7 run over the IR, and the result is
;;;; built as interned patterns. Every rejection is a SCHEMA-ERROR naming the
;;;; section it enforces.

(in-package #:cl-xml-vocabularies/relaxng)

(define-condition schema-error (error)
  ((section :initarg :section :reader schema-error-section)
   (message :initarg :message :reader schema-error-message))
  (:report (lambda (c s) (format s "RELAX NG §~a: ~a" (schema-error-section c) (schema-error-message c)))))

(defun fail (section fmt &rest args)
  (error 'schema-error :section section :message (apply #'format nil fmt args)))

(defparameter +rng-ns+ "http://relaxng.org/ns/structure/1.0")
(defparameter +xmlns-ns+ "http://www.w3.org/2000/xmlns")

(defvar *resolver* nil
  "Function (HREF BASE) -> (values ROOT-ELEMENT-NODE NEW-BASE) for §4.5-4.7
   externalRef/include, or NIL (external references then fail).")

;;; ---------------------------------------------------------------------------
;;; DOM helpers

(defun %type (n) (nav:node-type n))
(defun %el-p (n) (eq (%type n) :element))
(defun %ln (n) (nav:local-name n))
(defun %ns (n) (or (nav:namespace-uri n) ""))
(defun %kids (n) (nav:child-nodes n))
(defun %sv (n) (nav:string-value n))

(defun %attr (n name)
  "The value of N's no-namespace attribute NAME, or NIL."
  (let ((a (find-if (lambda (a) (and (string= (%ln a) name) (string= (%ns a) ""))) (nav:attributes n))))
    (and a (%sv a))))

(defun %xml-base (n)
  (let ((a (find-if (lambda (a) (and (string= (%ln a) "base")
                                     (string= (%ns a) "http://www.w3.org/XML/1998/namespace")))
                    (nav:attributes n))))
    (and a (%sv a))))

(defun trim (s) (string-trim '(#\Space #\Tab #\Newline #\Return) s))

(defun resolve-uri (ref base)
  "RFC 3986 §5.2, enough for relative paths: REF against BASE."
  (cond ((or (null base) (string= base "")) ref)
        ((or (search "://" ref) (and (plusp (length ref)) (char= (char ref 0) #\/))) ref)
        (t (let ((slash (position #\/ base :from-end t)))
             (if slash (concatenate 'string (subseq base 0 (1+ slash)) ref) ref)))))

;;; ---------------------------------------------------------------------------
;;; §3 full syntax: which attributes each element may carry

(defparameter *allowed-attributes*
  '(("element" "name" "ns" "datatypeLibrary") ("attribute" "name" "ns" "datatypeLibrary")
    ("group" "ns" "datatypeLibrary") ("interleave" "ns" "datatypeLibrary") ("choice" "ns" "datatypeLibrary")
    ("optional" "ns" "datatypeLibrary") ("zeroOrMore" "ns" "datatypeLibrary") ("oneOrMore" "ns" "datatypeLibrary")
    ("list" "ns" "datatypeLibrary") ("mixed" "ns" "datatypeLibrary") ("ref" "name" "ns" "datatypeLibrary")
    ("parentRef" "name" "ns" "datatypeLibrary") ("empty" "ns" "datatypeLibrary") ("text" "ns" "datatypeLibrary")
    ("value" "type" "ns" "datatypeLibrary") ("data" "type" "ns" "datatypeLibrary")
    ("notAllowed" "ns" "datatypeLibrary") ("externalRef" "href" "ns" "datatypeLibrary")
    ("grammar" "ns" "datatypeLibrary") ("param" "name" "ns" "datatypeLibrary")
    ("except" "ns" "datatypeLibrary") ("start" "combine" "ns" "datatypeLibrary")
    ("define" "name" "combine" "ns" "datatypeLibrary") ("div" "ns" "datatypeLibrary")
    ("include" "href" "ns" "datatypeLibrary") ("name" "ns" "datatypeLibrary")
    ("anyName" "ns" "datatypeLibrary") ("nsName" "ns" "datatypeLibrary")))

(defun check-attributes (n)
  (let ((allowed (cdr (assoc (%ln n) *allowed-attributes* :test #'string=))))
    (dolist (a (nav:attributes n))
      (when (and (string= (%ns a) "") (not (member (%ln a) allowed :test #'string=)))
        (fail "3" "attribute ~a is not allowed on ~a" (%ln a) (%ln n)))
      ;; an attribute IN the RELAX NG namespace is not an annotation (§4.1
      ;; drops only foreign ones) and no RELAX NG attribute is qualified
      (when (string= (%ns a) +rng-ns+)
        (fail "3" "qualified RELAX NG attribute ~a on ~a" (%ln a) (%ln n))))))

(defun rng-children (n)
  "The RELAX NG element children of N (§4.1: foreign elements are
   annotations and dropped). Non-whitespace text is an error (§3) except in
   value, param and name."
  (let ((out '()))
    (dolist (c (%kids n) (nreverse out))
      (case (%type c)
        (:element (cond ((member (%ln n) '("value" "param" "name") :test #'string=)
                         ;; text-only content: even a foreign element is an error
                         (when (string= (%ns n) +rng-ns+)
                           (fail "3" "~a holds text only" (%ln n))))
                        ((string= (%ns c) +rng-ns+) (push c out))))
        (:text (unless (or (member (%ln n) '("value" "param" "name") :test #'string=)
                           (whitespace-p (%sv c)))
                 (fail "3" "text is not allowed in ~a" (%ln n))))))))

;;; ---------------------------------------------------------------------------
;;; Context: inherited ns, datatypeLibrary and base (§4.3, §4.5, §4.9)

(defstruct cx ns dl base)

(defun uri-chars-ok-p (s)
  "RFC 2396: every character is a URI character, and every % begins an
   escape of two hex digits."
  (loop with i = 0 while (< i (length s))
        for c = (char s i)
        do (cond ((char= c #\%)
                  (unless (and (<= (+ i 3) (length s))
                               (digit-char-p (char s (+ i 1)) 16) (digit-char-p (char s (+ i 2)) 16))
                    (return nil))
                  (incf i 3))
                 ((or (alphanumericp c) (find c "-_.!~*'();/?:@&=+$,[]#")) (incf i))
                 (t (return nil)))
        finally (return t)))

(defun uri-ok-for-library-p (s)
  "§3 and §4.3: a datatypeLibrary value is empty or an absolute RFC 2396 URI
   without a fragment — a scheme, a colon and at least one character after it
   (spectest cases 56-58: \"foo:\", a bare %, a %xx that is not hex)."
  (or (string= s "")
      (and (not (find #\# s))
           (uri-chars-ok-p s)
           (let ((colon (position #\: s)))
             (and colon (plusp colon) (< (1+ colon) (length s))
                  (alpha-char-p (char s 0))
                  (every (lambda (c) (or (alphanumericp c) (find c "+-."))) (subseq s 0 colon)))))))

(defun child-cx (n cx)
  (let ((ns (%attr n "ns")) (dl (%attr n "datatypeLibrary")) (xb (%xml-base n)))
    (when (and dl (not (uri-ok-for-library-p dl)))
      (fail "4.3" "datatypeLibrary ~s is not an absolute URI without a fragment" dl))
    (make-cx :ns (if ns ns (cx-ns cx))
             :dl (if dl dl (cx-dl cx))
             :base (if xb (resolve-uri xb (cx-base cx)) (cx-base cx)))))

;;; ---------------------------------------------------------------------------
;;; QNames (§4.10) and name classes

(defun split-qname (s n)
  "(values NS LOCAL) of the QName S in N's namespace context; §4.10."
  (let* ((s (trim s)) (colon (position #\: s)))
    (if colon
        (let* ((prefix (subseq s 0 colon))
               (ns (if (string= prefix "xml")
                       "http://www.w3.org/XML/1998/namespace"   ; bound by definition
                       (nav:namespace-uri-for-prefix n prefix))))
          (unless ns (fail "4.10" "undeclared prefix ~a in ~s" prefix s))
          (values ns (subseq s (1+ colon))))
        (values nil s))))

(defun ncname-p (s)
  (and (plusp (length s)) (not (find #\: s))
       (let ((c (char s 0))) (or (alpha-char-p c) (char= c #\_)))
       (every (lambda (c) (or (alphanumericp c) (find c "._-") (> (char-code c) 127))) s)))

(defun qname-p (s)
  (let ((colon (position #\: s)))
    (if colon (and (ncname-p (subseq s 0 colon)) (ncname-p (subseq s (1+ colon)))) (ncname-p s))))

(defun parse-name-class (n cx)
  (let ((cx (child-cx n cx)))
    (check-attributes n)
    (let ((ln (%ln n)))
      (cond
        ((string= ln "name")
         (when (some #'%el-p (%kids n)) (fail "3" "name holds text only"))   ; case 86
         (let ((text (trim (%sv n))))
           (unless (qname-p text) (fail "3" "~s is not a QName" text))
           (multiple-value-bind (ns local) (split-qname text n)
             (list :name (or ns (cx-ns cx) "") local))))
        ((string= ln "anyName")
         (let ((ex (except-name-class n cx)))
           (when (and ex (nc-mentions ex '(:any-name :any-name-except)))
             (fail "4.16" "anyName inside anyName's except"))
           (if ex (list :any-name-except ex) (list :any-name))))
        ((string= ln "nsName")
         (let ((ex (except-name-class n cx)))
           (when (and ex (nc-mentions ex '(:any-name :any-name-except :ns-name :ns-name-except)))
             (fail "4.16" "anyName or nsName inside nsName's except"))
           (if ex (list :ns-name-except (or (cx-ns cx) "") ex) (list :ns-name (or (cx-ns cx) "")))))
        ((string= ln "choice")
         (let ((kids (mapcar (lambda (k) (parse-name-class k cx)) (rng-children n))))
           (unless kids (fail "3" "empty name-class choice"))
           (reduce (lambda (a b) (list :nc-choice a b)) kids)))
        (t (fail "3" "~a is not a name class" ln))))))

(defun except-name-class (n cx)
  (let ((kids (rng-children n)))
    (when kids
      (unless (and (= 1 (length kids)) (string= (%ln (first kids)) "except"))
        (fail "3" "~a allows only an except child" (%ln n)))
      (let* ((ex (first kids)) (ecx (child-cx ex cx)) (items (rng-children ex)))
        (check-attributes ex)
        (unless items (fail "3" "empty except"))
        (reduce (lambda (a b) (list :nc-choice a b))
                (mapcar (lambda (k) (parse-name-class k ecx)) items))))))

(defun nc-mentions (nc kinds)
  (or (member (first nc) kinds)
      (case (first nc)
        (:nc-choice (or (nc-mentions (second nc) kinds) (nc-mentions (third nc) kinds)))
        (:any-name-except (nc-mentions (second nc) kinds))
        (:ns-name-except (nc-mentions (third nc) kinds)))))

(defparameter *name-class-elements* '("name" "anyName" "nsName" "choice"))

;;; ---------------------------------------------------------------------------
;;; Patterns: DOM -> IR
;;;
;;; IR patterns: (:element NC P) (:attribute NC P) (:group P P) (:interleave P P)
;;; (:choice P P) (:one-or-more P) (:list P) (:empty) (:text) (:not-allowed)
;;; (:data DT PARAMS EXCEPT) (:value DT STRING CX-NODE) (:ref NAME) (:parent-ref NAME)
;;; (:grammar COMPONENTS). Components: (:start COMBINE P) (:define NAME COMBINE P).

(defvar *loading* nil "HREFs being loaded, for §4.6/§4.7 loop detection.")

(defun bin (op items)
  "§4.12: n-ary group/interleave/choice as left-nested binary."
  (reduce (lambda (a b) (list op a b)) items))

(defun parse-patterns (n cx)
  (let ((kids (rng-children n)))
    (unless kids (fail "3" "~a needs at least one pattern" (%ln n)))
    (mapcar (lambda (k) (parse-pattern k cx)) kids)))

(defun %named-content (n cx attribute-p)
  "(values NAME-CLASS CONTENT-ELEMENTS) of an element or attribute element:
   the name attribute (§4.8) or a leading name-class child."
  (let ((name (%attr n "name")) (kids (rng-children n)))
    (if name
        (progn (unless (qname-p (trim name)) (fail "3" "~s is not a QName" name))
               (multiple-value-bind (ns local) (split-qname name n)
                 ;; §4.8: an attribute's unprefixed name is in no namespace
                 ;; unless the attribute element itself carries ns
                 (values (list :name (or ns (if attribute-p (or (%attr n "ns") "") (or (cx-ns cx) ""))) local)
                         kids)))
        (progn (unless (and kids (member (%ln (first kids)) *name-class-elements* :test #'string=))
                 (fail "3" "~a needs a name" (%ln n)))
               (values (parse-name-class (first kids) cx) (rest kids))))))

(defun parse-element (n cx)
  (multiple-value-bind (nc content) (%named-content n cx nil)
    (unless content (fail "3" "element needs a pattern"))
    (list :element nc (bin :group (mapcar (lambda (k) (parse-pattern k cx)) content)))))

(defun parse-attribute (n cx)
  (multiple-value-bind (nc content) (%named-content n cx t)
    (when (> (length content) 1) (fail "3" "attribute takes at most one pattern"))
    (check-attribute-name-class nc)
    (list :attribute nc (if content (parse-pattern (first content) cx) (list :text)))))

(defun %empty-element (n kind)
  (when (rng-children n) (fail "3" "~a must be empty" (%ln n)))
  (list kind))

(defun %parse-ref (n)
  (when (rng-children n) (fail "3" "~a must be empty" (%ln n)))
  (let ((name (%attr n "name")))
    (unless (and name (ncname-p (trim name))) (fail "3" "~a needs an NCName name" (%ln n)))
    (list (if (string= (%ln n) "ref") :ref :parent-ref) (trim name))))

(defparameter *pattern-parsers*
  (list (cons "element" 'parse-element)
        (cons "attribute" 'parse-attribute)
        (cons "group" (lambda (n cx) (bin :group (parse-patterns n cx))))
        (cons "interleave" (lambda (n cx) (bin :interleave (parse-patterns n cx))))
        (cons "choice" (lambda (n cx) (bin :choice (parse-patterns n cx))))
        ;; §4.12-4.15: one child or an implicit group; optional, zeroOrMore
        ;; and mixed rewritten on the way in
        (cons "optional" (lambda (n cx) (list :choice (bin :group (parse-patterns n cx)) (list :empty))))
        (cons "zeroOrMore" (lambda (n cx) (list :choice (list :one-or-more (bin :group (parse-patterns n cx))) (list :empty))))
        (cons "oneOrMore" (lambda (n cx) (list :one-or-more (bin :group (parse-patterns n cx)))))
        (cons "list" (lambda (n cx) (list :list (bin :group (parse-patterns n cx)))))
        (cons "mixed" (lambda (n cx) (list :interleave (bin :group (parse-patterns n cx)) (list :text))))
        (cons "empty" (lambda (n cx) (declare (ignore cx)) (%empty-element n :empty)))
        (cons "text" (lambda (n cx) (declare (ignore cx)) (%empty-element n :text)))
        (cons "notAllowed" (lambda (n cx) (declare (ignore cx)) (%empty-element n :not-allowed)))
        (cons "ref" (lambda (n cx) (declare (ignore cx)) (%parse-ref n)))
        (cons "parentRef" (lambda (n cx) (declare (ignore cx)) (%parse-ref n)))
        (cons "value" 'parse-value)
        (cons "data" 'parse-data)
        (cons "grammar" (lambda (n cx) (list :grammar (parse-grammar-content n cx))))
        (cons "externalRef" (lambda (n cx) (when (rng-children n) (fail "3" "externalRef must be empty"))
                              (load-external-ref n cx))))
  "Pattern element name -> parser (N CX). §3's pattern elements, and only those.
   Named parsers are SYMBOLS, resolved at call time: most are defined
   further down this file than the table.")

(defun parse-pattern (n cx)
  (let ((parser (cdr (assoc (%ln n) *pattern-parsers* :test #'string=))))
    (unless parser (fail "3" "~a is not a pattern" (%ln n)))
    (let ((cx (child-cx n cx)))
      (check-attributes n)
      (funcall parser n cx))))

(defun nc-infinite-p (nc)
  "Does NC contain anyName or nsName anywhere (outside an except)? §7.3."
  (case (first nc)
    ((:any-name :any-name-except :ns-name :ns-name-except) t)
    (:nc-choice (or (nc-infinite-p (second nc)) (nc-infinite-p (third nc))))))

(defun check-attribute-name-class (nc)
  "§4.16: an attribute's name class may not contain xmlns, nor any name in
   the xmlns namespace."
  (labels ((walk (x)
             (case (first x)
               (:name (when (or (and (string= (second x) "") (string= (third x) "xmlns"))
                                (string= (second x) +xmlns-ns+))
                        (fail "4.16" "attribute named xmlns or in the xmlns namespace")))
               ((:ns-name :ns-name-except)
                (when (string= (second x) +xmlns-ns+) (fail "4.16" "attribute nsName for the xmlns namespace")))
               (:nc-choice (walk (second x)) (walk (third x))))
             ;; SYNTACTIC, so an except counts too: <anyName><except><name>xmlns
             ;; is an error although the class it denotes excludes xmlns
             ;; (spectest cases 173-174)
             (case (first x)
               (:any-name-except (walk (second x)))
               (:ns-name-except (walk (third x))))))
    (walk nc)))

(defun datatype-of (n cx default-type)
  (let* ((type (or (%attr n "type") default-type))
         (lib (if (%attr n "type") (or (cx-dl cx) "") "")))
    (let ((dt (find-datatype lib (trim type))))
      (unless dt (fail "4.16" "unknown datatype ~a in library ~s" type lib))
      dt)))

(defun parse-value (n cx)
  "§4.4: value without a type is the built-in token."
  (let* ((dt (datatype-of n cx "token"))
         (text (%sv n)))
    (dolist (c (%kids n)) (when (%el-p c) (fail "3" "value holds text only")))
    (let ((vcx (cons n (or (cx-ns cx) ""))))   ; (node . default ns) — §4.9's ns for QName values
      (unless (dt-allows* dt nil text vcx) (fail "4.16" "value ~s is not a ~a" text (dt-name dt)))
      (list :value dt text vcx))))

(defparameter *xsd-facets*
  '("length" "minLength" "maxLength" "pattern" "totalDigits" "fractionDigits"
    "minInclusive" "maxInclusive" "minExclusive" "maxExclusive"))

(defun parse-data (n cx)
  (unless (%attr n "type") (fail "3" "data needs a type"))
  (let* ((dt (datatype-of n cx nil)) (params '()) (except nil))
    (dolist (k (rng-children n))
      (cond ((string= (%ln k) "param")
             (when except (fail "3" "param after except"))
             (check-attributes k)
             (let ((name (%attr k "name")))
               (unless name (fail "3" "param needs a name"))
               (when (string= (dt-library dt) "")
                 (fail "4.16" "the built-in library takes no parameters"))
               (unless (member (trim name) *xsd-facets* :test #'string=)
                 (fail "4.16" "~a is not a parameter of ~a" name (dt-name dt)))
               (push (cons (trim name) (%sv k)) params)))
            ((string= (%ln k) "except")
             (when except (fail "3" "two excepts"))
             (check-attributes k)
             (setf except (bin :choice (parse-patterns k (child-cx k cx)))))
            (t (fail "3" "~a is not allowed in data" (%ln k)))))
    (list :data dt (nreverse params) except)))

;;; ---------------------------------------------------------------------------
;;; Grammars, include, externalRef (§4.5-4.7, §4.11)

(defun parse-grammar-content (n cx)
  "Components of a grammar/div/include, divs flattened (§4.11)."
  (let ((out '()))
    (dolist (k (rng-children n) (nreverse out))
      (let ((ln (%ln k)) (kcx (child-cx k cx)))
        (check-attributes k)
        (cond
          ((string= ln "start")
           (let ((ps (parse-patterns k kcx)))
             (when (> (length ps) 1) (fail "3" "start takes one pattern"))
             (push (list :start (combine-of k) (first ps)) out)))
          ((string= ln "define")
           (let ((name (%attr k "name")))
             (unless (and name (ncname-p (trim name))) (fail "3" "define needs an NCName name"))
             (push (list :define (trim name) (combine-of k) (bin :group (parse-patterns k kcx))) out)))
          ((string= ln "div") (dolist (c (parse-grammar-content k kcx)) (push c out)))
          ((string= ln "include") (dolist (c (load-include k kcx)) (push c out)))
          (t (fail "3" "~a is not allowed in a grammar" ln)))))))

(defun combine-of (n)
  (let ((c (%attr n "combine")))
    (when c
      (setf c (trim c))
      (unless (member c '("choice" "interleave") :test #'string=) (fail "3" "combine ~s" c)))
    c))

(defun %load (n cx)
  (let ((href (%attr n "href")))
    (unless href (fail "3" "~a needs an href" (%ln n)))
    (let ((href (trim href)))
      (when (find #\# href) (fail "4.5" "href ~s has a fragment" href))
      (let ((abs (resolve-uri href (cx-base cx))))
        (when (member abs *loading* :test #'string=) (fail "4.6" "~a refers to itself" abs))
        (unless *resolver* (fail "4.5" "no resolver for ~a" href))
        (multiple-value-bind (root new-base) (funcall *resolver* href (cx-base cx))
          (unless root (fail "4.5" "cannot resolve ~a" href))
          (values root (or new-base abs) abs))))))

(defun load-external-ref (n cx)
  "§4.6: the referenced schema is a pattern; the externalRef's ns is
   inherited by its root when that root has none."
  (multiple-value-bind (root base abs) (%load n cx)
    (let ((*loading* (cons abs *loading*)))
      (unless (and (%el-p root) (string= (%ns root) +rng-ns+)) (fail "4.6" "~a is not a RELAX NG pattern" abs))
      (parse-pattern root (make-cx :ns (if (%attr root "ns") nil (cx-ns cx)) :dl "" :base base)))))

(defun load-include (n cx)
  "§4.7: the included grammar's components, minus the start and defines the
   include element itself overrides (each override must exist there)."
  (multiple-value-bind (root base abs) (%load n cx)
    (let ((*loading* (cons abs *loading*)))
      (unless (and (%el-p root) (string= (%ns root) +rng-ns+) (string= (%ln root) "grammar"))
        (fail "4.7" "~a is not a grammar" abs))
      (let* ((included (parse-grammar-content
                        root (make-cx :ns (if (%attr root "ns") nil (cx-ns cx)) :dl "" :base base)))
             (own (parse-grammar-content n cx))
             (own-start (find :start own :key #'first))
             (own-names (remove-duplicates (mapcar #'second (remove :start own :key #'first)) :test #'string=)))
        (when (and own-start (not (find :start included :key #'first)))
          (fail "4.7" "include overrides start but ~a has none" abs))
        (dolist (nm own-names)
          (unless (find nm (remove :start included :key #'first) :key #'second :test #'string=)
            (fail "4.7" "include overrides ~a but ~a does not define it" nm abs)))
        (append (remove-if (lambda (c) (or (and own-start (eq (first c) :start))
                                           (and (eq (first c) :define)
                                                (member (second c) own-names :test #'string=))))
                           included)
                own)))))

;;; ---------------------------------------------------------------------------
;;; §4.17 combine and §4.18 grammar: one flat set of uniquely named defines

(defvar *defines* nil "Hash: unique name -> IR pattern, filled by FLATTEN.")
(defvar *counter* 0)

(defun combine-components (comps)
  "(values START-P DEFINES-ALIST) of one grammar's components (§4.17)."
  (flet ((merge-group (items what)
           (let ((plain (remove-if #'identity items :key #'second))
                 (combines (remove-duplicates (remove nil (mapcar #'second items)) :test #'string=)))
             (when (> (length plain) 1) (fail "4.17" "~a defined more than once without combine" what))
             (when (> (length combines) 1) (fail "4.17" "~a combined both by choice and interleave" what))
             (let ((op (if (equal (first combines) "interleave") :interleave :choice)))
               (bin op (mapcar #'third items))))))
    (let* ((starts (mapcar (lambda (c) (list :start (second c) (third c)))
                           (remove-if-not (lambda (c) (eq (first c) :start)) comps)))
           (defs (remove-if-not (lambda (c) (eq (first c) :define)) comps))
           (names (remove-duplicates (mapcar #'second defs) :test #'string= :from-end t)))
      (unless starts (fail "4.18" "a grammar must have a start"))
      (values (merge-group starts "start")
              (mapcar (lambda (nm)
                        (cons nm (merge-group (mapcar (lambda (d) (list nm (third d) (fourth d)))
                                                      (remove-if-not (lambda (d) (string= (second d) nm)) defs))
                                              nm)))
                      names)))))

(defun flatten (p scope parent)
  "Rename P's refs into the flat define space. SCOPE maps this grammar's
   names to unique names; PARENT is the enclosing grammar's scope."
  (ecase (first p)
    ((:empty :text :not-allowed :value) p)
    (:data (list :data (second p) (third p) (and (fourth p) (flatten (fourth p) scope parent))))
    ((:element :attribute) (list (first p) (second p) (flatten (third p) scope parent)))
    ((:group :interleave :choice) (list (first p) (flatten (second p) scope parent) (flatten (third p) scope parent)))
    ((:one-or-more :list) (list (first p) (flatten (second p) scope parent)))
    (:ref (let ((u (cdr (assoc (second p) scope :test #'string=))))
            (unless u (fail "4.18" "ref to undefined ~a" (second p)))
            (list :ref u)))
    (:parent-ref (unless parent (fail "4.18" "parentRef outside a nested grammar"))
                 (let ((u (cdr (assoc (second p) parent :test #'string=))))
                   (unless u (fail "4.18" "parentRef to undefined ~a" (second p)))
                   (list :ref u)))
    (:grammar (multiple-value-bind (start defs) (combine-components (second p))
                (let ((inner (mapcar (lambda (d) (cons (car d) (format nil "~a.~d" (car d) (incf *counter*)))) defs)))
                  (dolist (d defs)
                    (setf (gethash (cdr (assoc (car d) inner :test #'string=)) *defines*)
                          (flatten (cdr d) inner scope)))
                  (flatten start inner scope))))))

;;; ---------------------------------------------------------------------------
;;; §4.19 define/ref: expand refs to non-element defines; every element in
;;; its own define. §4.20-4.21: notAllowed and empty propagate.

(defun %na-p (x) (eq (first x) :not-allowed))
(defun %em-p (x) (eq (first x) :empty))

(defun %reduce-sequence (op a b)
  "§4.20/§4.21 for group and interleave: notAllowed absorbs, empty is the unit."
  (cond ((or (%na-p a) (%na-p b)) (list :not-allowed))
        ((%em-p a) b) ((%em-p b) a)
        (t (list op a b))))

(defun %reduce-choice (a b)
  "§4.20: notAllowed is the unit of choice; §4.21: empty moves second, and a
   choice of two empties is empty."
  (cond ((%na-p a) b) ((%na-p b) a)
        ((and (%em-p a) (%em-p b)) (list :empty))
        ((%em-p a) (list :choice b a))
        (t (list :choice a b))))

(defun reduce-ir (p)
  "§4.20 (notAllowed) and §4.21 (empty) on one IR pattern, bottom-up."
  (case (first p)
    ((:group :interleave) (%reduce-sequence (first p) (reduce-ir (second p)) (reduce-ir (third p))))
    (:choice (%reduce-choice (reduce-ir (second p)) (reduce-ir (third p))))
    (:one-or-more (let ((a (reduce-ir (second p))))
                    (if (or (%na-p a) (%em-p a)) a (list :one-or-more a))))
    (:list (let ((a (reduce-ir (second p)))) (if (%na-p a) a (list :list a))))
    (:attribute (let ((a (reduce-ir (third p)))) (if (%na-p a) a (list :attribute (second p) a))))
    (:data (list :data (second p) (third p) (and (fourth p) (reduce-ir (fourth p)))))
    (:element (list :element (second p) (reduce-ir (third p))))
    (t p)))

(defvar *element-defines* nil "Hash: unique name -> (:element NC P), after §4.19.")
(defvar *hoisted* nil "EQ hash: an inline element's IR node -> the define it was hoisted into.")

(defun refs-of (p)
  (case (first p)
    (:ref (list (second p)))
    ((:group :interleave :choice) (append (refs-of (second p)) (refs-of (third p))))
    ((:one-or-more :list) (refs-of (second p)))
    (:attribute (refs-of (third p)))
    (:data (and (fourth p) (refs-of (fourth p))))))

(defun prune-unreachable (start)
  "§4.20: remove element defines that normalization left unreachable."
  (let ((seen (make-hash-table :test 'equal)) (todo (refs-of start)))
    (loop while todo
          do (let ((r (pop todo)))
               (unless (gethash r seen)
                 (setf (gethash r seen) t)
                 (let ((e (gethash r *element-defines*)))
                   (when (consp e) (setf todo (append (refs-of (third e)) todo)))))))
    (let ((dead '()))
      (maphash (lambda (k v) (declare (ignore v)) (unless (gethash k seen) (push k dead))) *element-defines*)
      (dolist (k dead) (remhash k *element-defines*)))))

(defun expand (p seen)
  "Inline refs to non-element defines; hoist element patterns into their own
   defines. SEEN are non-element defines on the current expansion path —
   meeting one again is §4.19's infinite expansion."
  (ecase (first p)
    ((:empty :text :not-allowed :value) p)
    (:data (list :data (second p) (third p) (and (fourth p) (expand (fourth p) seen))))
    ((:group :interleave :choice) (list (first p) (expand (second p) seen) (expand (third p) seen)))
    ((:one-or-more :list) (list (first p) (expand (second p) seen)))
    (:attribute (list :attribute (second p) (expand (third p) seen)))
    ;; An inline element is hoisted ONCE, keyed by its IR node's identity:
    ;; every inlining of the define it sits in shares that node. Hoisting it
    ;; afresh each time recursed forever when a non-element define holds
    ;; elements whose content refers back to it — the RELAX NG schema for
    ;; RELAX NG's nameClass (compacttest case 3).
    (:element (let ((name (gethash p *hoisted*)))
                (unless name
                  (setf name (format nil "e.~d" (incf *counter*))
                        (gethash p *hoisted*) name
                        (gethash name *element-defines*) :pending
                        (gethash name *element-defines*) (list :element (second p) (expand (third p) nil))))
                (list :ref name)))
    (:ref (let* ((name (second p)) (target (gethash name *defines*)))
            (cond ((eq (first target) :element)
                   (let ((en (concatenate 'string "d." name)))
                     (unless (gethash en *element-defines*)
                       (setf (gethash en *element-defines*) :pending)
                       (setf (gethash en *element-defines*) (list :element (second target) (expand (third target) nil))))
                     (list :ref en)))
                  ((member name seen :test #'string=)
                   (fail "4.19" "~a refers to itself without an element in between" name))
                  (t (expand target (cons name seen))))))))

;;; ---------------------------------------------------------------------------
;;; §7 restrictions, on the simplified IR

;;; §7.1 PROHIBITED PATHS, as the spec states them: a pattern of kind K may
;;; not have an ancestor of kind A. Data, not code — the first cut was one
;;; 40-branch function (cc 40, which the gate's complexity ratchet refused);
;;; the spec's own form is a table, so the code's is too.
(defparameter *prohibited-paths*
  '(;; §7.1.1 attribute//ref, attribute//attribute
    ("7.1.1" :attribute :ref :attribute)
    ;; §7.1.2 oneOrMore//group//attribute, oneOrMore//interleave//attribute
    ("7.1.2" :one-or-more-group :attribute)
    ;; §7.1.3 list//list, list//ref, list//attribute, list//text, list//interleave
    ("7.1.3" :list :list :ref :attribute :text :interleave)
    ;; §7.1.4 data/except//attribute, ref, text, list, group, interleave, oneOrMore, empty
    ("7.1.4" :except :attribute :ref :text :list :group :interleave :one-or-more :empty)
    ;; §7.1.5 start//attribute, data, value, text, list, group, interleave, oneOrMore, empty
    ("7.1.5" :start :attribute :data :value :text :list :group :interleave :one-or-more :empty))
  "(SECTION ANCESTOR-FLAG KIND...): a pattern of any KIND below an ancestor
   carrying ANCESTOR-FLAG is prohibited by SECTION.")

(defun ir-children (p)
  "The sub-patterns of IR pattern P, with the context flag each one adds."
  (case (first p)
    (:attribute (list (cons (third p) :attribute)))
    (:one-or-more (list (cons (second p) :one-or-more)))
    (:list (list (cons (second p) :list)))
    ((:group :interleave) (list (cons (second p) :group) (cons (third p) :group)))
    (:choice (list (cons (second p) nil) (cons (third p) nil)))
    (:data (and (fourth p) (list (cons (fourth p) :except))))))

(defun child-context (flag ctx)
  "CTX for a child reached through FLAG: a group/interleave under oneOrMore
   is what §7.1.2 names."
  (case flag
    ((nil) ctx)
    (:group (if (member :one-or-more ctx) (cons :one-or-more-group ctx) ctx))
    (t (cons flag ctx))))

(defun restrict (p ctx)
  "§7.1 over P, whose ancestors are described by CTX; and §7.3's rule that
   an attribute with an infinite name class sits under oneOrMore."
  (dolist (row *prohibited-paths*)
    (destructuring-bind (section flag &rest kinds) row
      (when (and (member flag ctx) (member (first p) kinds))
        (fail section "~(~a~) is not allowed below ~(~a~)" (first p) flag))))
  (when (and (eq (first p) :attribute) (nc-infinite-p (second p)) (not (member :one-or-more ctx)))
    (fail "7.3" "an attribute with an infinite name class outside oneOrMore"))
  (loop for (child . flag) in (ir-children p)
        do (restrict child (child-context flag ctx))))

(defun content-type (p)
  "One of :empty :complex :simple, or NIL when P's content is not groupable."
  (ecase (first p)
    ((:value :data :list) :simple)
    (:text :complex)
    (:empty :empty)
    (:ref :complex)
    (:not-allowed :empty)
    (:attribute (and (content-type (third p)) :empty))
    (:one-or-more (let ((c (content-type (second p)))) (and c (groupable c c) c)))
    (:choice (let ((a (content-type (second p))) (b (content-type (third p))))
               (and a b (content-max a b))))
    ((:group :interleave)
     (let ((a (content-type (second p))) (b (content-type (third p))))
       (and a b (groupable a b) (content-max a b))))))

(defun groupable (a b) (or (eq a :empty) (eq b :empty) (and (eq a :complex) (eq b :complex))))
(defun content-max (a b)
  (let ((order '(:empty :complex :simple)))
    (if (> (position a order) (position b order)) a b)))

;;; §7.3/§7.4 name-class overlap
(defun nc-overlap (a b)
  "Do name classes A and B share a name? Tested on representative names."
  (let ((cands '()))
    (labels ((collect (nc)
               (case (first nc)
                 (:name (push (list (second nc) (third nc)) cands))
                 ((:ns-name :ns-name-except) (push (list (second nc) (string (code-char 1))) cands)
                  (when (third nc) (collect (third nc))))
                 (:any-name (push (list (string (code-char 1)) (string (code-char 1))) cands))
                 (:any-name-except (push (list (string (code-char 1)) (string (code-char 1))) cands) (collect (second nc)))
                 (:nc-choice (collect (second nc)) (collect (third nc))))))
      (collect a) (collect b)
      (some (lambda (c) (and (nc-contains a (first c) (second c)) (nc-contains b (first c) (second c)))) cands))))

(defun attr-ncs (p)
  (case (first p)
    (:attribute (list (second p)))
    ((:group :interleave :choice) (append (attr-ncs (second p)) (attr-ncs (third p))))
    (:one-or-more (attr-ncs (second p)))))

(defun el-ncs (p)
  (case (first p)
    (:ref (let ((e (gethash (second p) *element-defines*))) (and (consp e) (list (second e)))))
    ((:group :interleave :choice) (append (el-ncs (second p)) (el-ncs (third p))))
    (:one-or-more (el-ncs (second p)))))

(defun has-text (p)
  (case (first p)
    (:text t)
    ((:group :interleave :choice) (or (has-text (second p)) (has-text (third p))))
    (:one-or-more (has-text (second p)))))

(defun check-overlaps (p)
  (case (first p)
    ((:group :interleave)
     (let ((a (attr-ncs (second p))) (b (attr-ncs (third p))))
       (dolist (x a) (dolist (y b) (when (nc-overlap x y) (fail "7.3" "duplicate attribute")))))
     (when (eq (first p) :interleave)
       (let ((a (el-ncs (second p))) (b (el-ncs (third p))))
         (dolist (x a) (dolist (y b) (when (nc-overlap x y) (fail "7.4" "an element on both sides of interleave")))))
       (when (and (has-text (second p)) (has-text (third p))) (fail "7.4" "text on both sides of interleave")))
     (check-overlaps (second p)) (check-overlaps (third p)))
    (:choice (check-overlaps (second p)) (check-overlaps (third p)))
    (:one-or-more (check-overlaps (second p)))
    (:attribute (check-overlaps (third p)))
    (:list (check-overlaps (second p)))))

;;; ---------------------------------------------------------------------------
;;; Build patterns

(defun build (p elements)
  (ecase (first p)
    (:empty (p-empty)) (:text (p-text)) (:not-allowed (p-not-allowed))
    (:group (p-group (build (second p) elements) (build (third p) elements)))
    (:interleave (p-interleave (build (second p) elements) (build (third p) elements)))
    (:choice (p-choice (build (second p) elements) (build (third p) elements)))
    (:one-or-more (p-one-or-more (build (second p) elements)))
    (:list (p-list (build (second p) elements)))
    (:attribute (p-attribute (second p) (build (third p) elements)))
    (:data (if (fourth p)
               (p-data-except (second p) (third p) (build (fourth p) elements))
               (p-data (second p) (third p))))
    (:value (p-value (second p) (third p) (fourth p)))
    (:ref (or (gethash (second p) elements) (fail "4.19" "internal: no element for ~a" (second p))))))

(defmacro with-schema-state (&body body)
  `(let ((*interned* (make-hash-table :test 'equal))
         (*defines* (make-hash-table :test 'equal))
         (*element-defines* (make-hash-table :test 'equal))
         (*hoisted* (make-hash-table :test 'eq))
         (*counter* 0) (*loading* nil))
     (%init-atoms)
     ,@body))

(defun simplify-schema (root base)
  "The simplified start IR of the schema at ROOT, with *ELEMENT-DEFINES*
   filled: §4 in the spec's order, then §7. Signals SCHEMA-ERROR."
  (unless (and (%el-p root) (string= (%ns root) +rng-ns+))
    (fail "3" "the root is not a RELAX NG element"))
  (let* ((ir (parse-pattern root (make-cx :ns "" :dl "" :base base)))
         (ir (if (eq (first ir) :grammar) ir (list :grammar (list (list :start nil ir)))))
         (start (flatten ir nil nil))
         ;; THE SPEC'S ORDER, which two spectest cases pin from both sides:
         ;; §4.19 (and its recursion check) BEFORE §4.20's notAllowed
         ;; normalization — case 214 recurses without an element under
         ;; group(notAllowed, ref) and is incorrect — and §4.20 ends by
         ;; dropping defines no longer reachable, BEFORE §7 — case 336's
         ;; ungroupable element sits under group(notAllowed, …) and the
         ;; schema is correct.
         (start (reduce-ir (expand start nil))))
    (maphash (lambda (k v) (setf (gethash k *element-defines*) (list :element (second v) (reduce-ir (third v)))))
             *element-defines*)
    ;; §4.20's last step: only element defines still reachable from start
    (prune-unreachable start)
    ;; §7 on the start and on every element's content
    (restrict start (list :start))
    (maphash (lambda (k v) (declare (ignore k))
               (restrict (third v) nil)
               (unless (content-type (third v)) (fail "7.2" "element content mixes strings and elements"))
               (check-overlaps (third v)))
             *element-defines*)
    (check-overlaps start)
    start))

(defun compile-schema (root &key (base ""))
  "The start pattern of the RELAX NG schema whose root element node is ROOT.
   Signals SCHEMA-ERROR for an incorrect schema."
  (with-schema-state
    (let ((start (simplify-schema root base))
          (elements (make-hash-table :test 'equal)))
      ;; element objects first (the graph cycles through them), then contents
      (maphash (lambda (k v) (setf (gethash k elements) (p-element (second v)))) *element-defines*)
      (maphash (lambda (k v) (set-element-content (gethash k elements) (build (third v) elements)))
               *element-defines*)
      (build start elements))))

(defun schema-signature (root &key (base ""))
  "A canonical s-expression of the SIMPLIFIED schema at ROOT: two schemas
   with equal signatures mean the same thing — element defines renamed in
   first-reached order, datatypes as (LIBRARY NAME), params sorted. Blind to
   annotations, which simplification drops (§4.1)."
  (with-schema-state
    (let* ((start (simplify-schema root base))
           (names (make-hash-table :test 'equal)) (order '()) (n 0))
      (labels ((canon (p)
                 (case (first p)
                   (:ref (let ((nm (second p)))
                           (unless (gethash nm names)
                             (setf (gethash nm names) (format nil "E~d" (incf n)))
                             (push nm order))
                           (list :ref (gethash nm names))))
                   (:data (list :data (dt-library (second p)) (dt-name (second p))
                                (sort (copy-list (third p)) #'string< :key #'car)
                                (and (fourth p) (canon (fourth p)))))
                   (:value (let ((cx (fourth p)))
                             (list :value (dt-library (second p)) (dt-name (second p)) (third p)
                                   (if (consp cx) (cdr cx) nil))))
                   ((:group :interleave :choice) (list (first p) (canon (second p)) (canon (third p))))
                   ((:one-or-more :list) (list (first p) (canon (second p))))
                   ((:attribute :element) (list (first p) (second p) (canon (third p))))
                   (t p))))
        (let* ((s (canon start))
               (defs (loop with done = (make-hash-table :test 'equal)
                           for todo = (reverse order) then (reverse order)
                           for next = (find-if-not (lambda (x) (gethash x done)) todo)
                           while next
                           collect (progn (setf (gethash next done) t)
                                          (let ((e (gethash next *element-defines*)))
                                            (list (gethash next names) (second e) (canon (third e))))))))
          (list :start s :defines defs))))))
;;; ---------------------------------------------------------------------------
;;; Instances

(defun instance-tree (el)
  "The DOM element EL as (:element NS LOCAL ATTS CHILDREN CX): attributes
   (NS LOCAL VALUE) without namespace declarations, children with adjacent
   text coalesced and comments/PIs dropped."
  (let ((atts (loop for a in (nav:attributes el)
                    unless (or (string= (%ns a) +xmlns-ns+) (string= (%ln a) "xmlns"))
                      collect (list (%ns a) (%ln a) (%sv a))))
        (kids '()) (buf nil))
    (flet ((flush () (when buf (push (list :text (apply #'concatenate 'string (nreverse buf))) kids) (setf buf nil))))
      (dolist (c (%kids el))
        (case (%type c)
          (:text (push (%sv c) buf))
          (:element (flush) (push (instance-tree c) kids))))
      (flush))
    (list :element (%ns el) (%ln el) atts (nreverse kids) el)))

(defun validate (start root)
  "Does the DOM element ROOT match START? The first value is MATCHES-P's,
   as it always was. When it is NIL a SECOND value names the first failure
   (FIRST-FAILURE): a plist whose :PATH is the element (/a[1]/b[2]),
   :PROBLEM the kind, :EXPECTED what the grammar allowed there and :MESSAGE
   all of it in a sentence. Added 2026-10-08 (afl-lead E4): a bare NIL cost
   internal record plan-0001 S2 two rounds of finding the failure by hand. A caller reading
   one value sees nothing new, and a matching instance costs nothing more.

   The derivatives are interned in a table of this call's own (*INTERNED*
   bound), so they die when it returns. COMPILE-SCHEMA binds its own; the
   derivatives used the global one, which only grew: after the full gate's
   xforms and code-dom-schema suites it held 193,364 patterns, 76 MB that
   the gate carried into xslt40-gate (internal record plan-0101 S1)."
  (let* ((*interned* (make-hash-table :test 'equal))
         (instance (instance-tree root))
         (ok (matches-p start instance)))
    (if ok
        ok
        (values nil (first-failure start instance)))))
