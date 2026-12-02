;;;; src/relaxng/compact.lisp — the RELAX NG COMPACT syntax
;;;; (specs/relaxng-compact-20021121.xml), read by translating it to the XML
;;;; syntax — two readers, one semantics: the result goes through the same
;;;; RELAX NG §4 simplification and RELAX NG §7 restrictions as a schema
;;;; written in XML. Bare section numbers in this file are the COMPACT
;;;; syntax's (spec-cohesion's *spec-prefixes* maps it so).
;;;;
;;;; Text → tokens (§3; \x{N} escapes first, being "completely equivalent to
;;;; entering the corresponding character directly") → a recursive-descent
;;;; parse of §2's grammar, with §4's declarations and §5's annotations →
;;;; an XML tree as Lisp data → serialized → parsed by the engine.
;;;;
;;;; A COMPACT-ERROR is a SCHEMA-ERROR whose section is the compact syntax's.

(in-package #:cl-xml-vocabularies/relaxng)

(defparameter +annotations-ns+ "http://relaxng.org/ns/compatibility/annotations/1.0")

(defun cfail (section fmt &rest args)
  (error 'schema-error :section (format nil "compact ~a" section)
                       :message (apply #'format nil fmt args)))

(defparameter *keywords*
  '("attribute" "default" "datatypes" "div" "element" "empty" "external" "grammar"
    "include" "inherit" "list" "mixed" "namespace" "notAllowed" "parent" "start"
    "string" "text" "token"))

;;; ---------------------------------------------------------------------------
;;; §3 Lexical structure

(defvar *escaped* nil
  "Bit vector over the expanded text: 1 where the character came from an
   escape. §3's equivalence has one exception the tests pin: an escaped
   newline may sit inside a single-quoted literal (compacttest 41, 43).")

(defun xml-char-code-p (code)
  (or (member code '(#x9 #xA #xD)) (<= #x20 code #xD7FF) (<= #xE000 code #xFFFD) (<= #x10000 code #x10FFFF)))

(defun expand-escapes (text)
  "\\x{N} → the character N (hex), everywhere (§3). (values TEXT ESCAPED)."
  (let ((escaped (make-array (length text) :element-type 'bit :fill-pointer 0)))
   (values
  (with-output-to-string (o)
    (loop with i = 0 while (< i (length text))
          do (if (and (char= (char text i) #\\)
                      (< (1+ i) (length text)) (char= (char text (1+ i)) #\x))
                 (let ((j (1+ i)))
                   (loop while (and (< j (length text)) (char= (char text j) #\x)) do (incf j))
                   (if (and (< j (length text)) (char= (char text j) #\{))
                       (let* ((close (position #\} text :start j))
                              (hex (and close (subseq text (1+ j) close)))
                              (code (and hex (plusp (length hex)) (every (lambda (c) (digit-char-p c 16)) hex)
                                         (parse-integer hex :radix 16))))
                         (unless (and code (xml-char-code-p code)) (cfail "3" "bad escape at ~d" i))
                         (write-char (code-char code) o) (vector-push-extend 1 escaped)
                         (setf i (1+ close)))
                       (progn (write-char #\\ o) (vector-push-extend 0 escaped) (incf i))))
                 (progn (write-char (char text i) o) (vector-push-extend 0 escaped) (incf i)))))
    escaped)))

(defun ncname-start-p (c) (or (alpha-char-p c) (char= c #\_) (> (char-code c) 127)))
(defun ncname-char-p (c) (or (ncname-start-p c) (digit-char-p c) (find c ".-") (> (char-code c) 127)))

(defvar *src* "" "The escape-expanded text being tokenized.")
(defvar *pos* 0 "The tokenizer's position in *SRC*.")

(defun peekc (&optional (k 0))
  (let ((j (+ *pos* k))) (and (< j (length *src*)) (char *src* j))))

(defun read-ncname ()
  (let ((start *pos*))
    (loop while (and (peekc) (ncname-char-p (peekc))) do (incf *pos*))
    (subseq *src* start *pos*)))

(defun literal-end (q from)
  "The closing Q of a one-quote literal from FROM; an UNescaped newline
   first is an error, an escaped one is content (compacttest 41, 43)."
  (let ((end (position-if (lambda (c) (or (char= c q) (char= c #\Newline))) *src* :start from)))
    (cond ((null end) (cfail "2" "unterminated literal"))
          ((char= (char *src* end) q) end)
          ((= 1 (bit *escaped* end)) (literal-end q (1+ end)))
          (t (cfail "2" "unterminated literal")))))

(defun scan-literal ()
  (let* ((q (peekc)) (triple (and (eql (peekc 1) q) (eql (peekc 2) q))))
    (if triple
        (let ((end (search (make-string 3 :initial-element q) *src* :start2 (+ *pos* 3))))
          (unless end (cfail "2" "unterminated literal"))
          (prog1 (list :literal (subseq *src* (+ *pos* 3) end)) (setf *pos* (+ end 3))))
        (let ((end (literal-end q (1+ *pos*))))
          (prog1 (list :literal (subseq *src* (1+ *pos*) end)) (setf *pos* (1+ end)))))))

(defun blank-line-before-p (i)
  "Is there a blank line between position I and the line above it?"
  (flet ((back-over-space (k) (loop while (and (>= k 0) (member (char *src* k) '(#\Space #\Tab))) do (decf k)) k))
    (let ((k (back-over-space (1- i))))
      (and (>= k 1) (char= (char *src* k) #\Newline)
           (let ((m (back-over-space (1- k)))) (and (>= m 0) (char= (char *src* m) #\Newline)))))))

(defun scan-doc (toks)
  "A ## line: merged into a :doc directly above it unless a blank line
   separates them (§5.2). Returns the new token list."
  (let* ((eol (or (position #\Newline *src* :start *pos*) (length *src*)))
         (body (string-left-trim "#" (subseq *src* (+ *pos* 2) eol)))
         (body (if (and (plusp (length body)) (char= (char body 0) #\Space)) (subseq body 1) body))
         (prev (first toks)))
    (prog1 (if (and prev (eq (first prev) :doc) (not (blank-line-before-p *pos*)))
               (progn (setf (second prev) (format nil "~a~%~a" (second prev) body)) toks)
               (cons (list :doc body) toks))
      (setf *pos* eol))))

(defun scan-name ()
  (let ((a (read-ncname)))
    (cond ((and (eql (peekc) #\:) (eql (peekc 1) #\*)) (incf *pos* 2) (list :nsname a))
          ((and (eql (peekc) #\:) (peekc 1) (ncname-start-p (peekc 1)))
           (incf *pos*) (list :cname a (read-ncname)))
          (t (list :name a)))))

(defun scan-quoted-identifier ()
  (incf *pos*)
  (unless (and (peekc) (ncname-start-p (peekc))) (cfail "3" "\\ must quote an identifier"))
  (list :qid (read-ncname)))

(defparameter *two-char-punct* '("|=" "&=" ">>"))

(defun scan-punct ()
  (let ((two (and (peekc 1) (coerce (list (peekc) (peekc 1)) 'string))))
    (cond ((member two *two-char-punct* :test #'equal) (incf *pos* 2) (list :punct two))
          ((find (peekc) "{}()[]=,&|?*+-~") (incf *pos*) (list :punct (string (peekc -1))))
          (t (cfail "3" "unexpected character ~s" (peekc))))))

(defun tokenize (text)
  "Tokens: (:name S) (:cname P L) (:nsname P) (:qid S) (:literal S) (:punct S)
   (:doc S) (:eof). ## lines become :doc tokens; adjacent ones merge unless a
   blank line separates them (§5.2)."
  (multiple-value-bind (*src* *escaped*) (expand-escapes (substitute #\Newline #\Return text))
    (let ((*pos* 0) (toks '()))
      (loop for c = (peekc)
            do (cond
                 ((null c) (push (list :eof) toks) (return))
                 ((member c '(#\Space #\Tab #\Newline)) (incf *pos*))
                 ((and (char= c #\#) (eql (peekc 1) #\#)) (setf toks (scan-doc toks)))
                 ((char= c #\#) (setf *pos* (or (position #\Newline *src* :start *pos*) (length *src*))))
                 ((or (char= c #\") (char= c #\')) (push (scan-literal) toks))
                 ((char= c #\\) (push (scan-quoted-identifier) toks))
                 ((ncname-start-p c) (push (scan-name) toks))
                 (t (push (scan-punct) toks))))
      (nreverse toks))))

;;; ---------------------------------------------------------------------------
;;; Parser state

(defvar *toks*)
(defvar *ns-decls*)      ; prefix -> uri or :inherit
(defvar *default-ns*)    ; uri or :inherit
(defvar *dt-decls*)      ; prefix -> uri
(defvar *uses-annotations*)

(defun tok () (first *toks*))
(defun tok2 () (second *toks*))
(defun next () (pop *toks*))
(defun punct-p (s &optional (tk (tok))) (and (eq (first tk) :punct) (string= (second tk) s)))
(defun kw-p (s &optional (tk (tok))) (and (eq (first tk) :name) (string= (second tk) s)))
(defun expect (s) (unless (punct-p s) (cfail "2" "expected ~a, found ~s" s (tok))) (next))

(defun identifier-or-keyword ()
  (let ((tk (next)))
    (case (first tk) ((:name :qid) (second tk)) (t (cfail "2" "expected a name, found ~s" tk)))))

(defun identifier ()
  (let ((tk (next)))
    (case (first tk)
      (:qid (second tk))
      (:name (when (member (second tk) *keywords* :test #'string=)
               (cfail "2" "keyword ~a used as an identifier (quote it with \\)" (second tk)))
             (second tk))
      (t (cfail "2" "expected an identifier, found ~s" tk)))))

(defun literal ()
  (unless (eq (first (tok)) :literal) (cfail "2" "expected a literal, found ~s" (tok)))
  (let ((s (second (next))))
    (loop while (punct-p "~")
          do (next)
             (unless (eq (first (tok)) :literal) (cfail "2" "~ must join literals"))
             (setf s (concatenate 'string s (second (next)))))
    s))

;;; XML tree: (:el NAME ATTRS CHILDREN), NAME a string (RELAX NG elements
;;; unprefixed; foreign ones "prefix:local"); ATTRS ((NAME . VALUE)...);
;;; children nodes or strings.

(defun el (name attrs &rest children) (list :el name attrs children))

(defparameter +xml-ns+ "http://www.w3.org/XML/1998/namespace")

(defun check-ns-binding (prefix u)
  "§4: xmlns is not a prefix, its URI binds no prefix, and the xml URI
   binds only xml."
  (when (equal prefix "xmlns") (cfail "4" "xmlns cannot be declared"))
  (when (equal u "http://www.w3.org/2000/xmlns") (cfail "4" "the xmlns namespace cannot be bound"))
  (when (and (equal prefix "xml") (not (equal u +xml-ns+))) (cfail "4" "xml is bound to its own namespace"))
  (when (and (equal u +xml-ns+) (not (equal prefix "xml"))) (cfail "4" "~a: the xml namespace binds only xml" prefix)))

(defun ns-uri (prefix)
  (cond ((string= prefix "xml") "http://www.w3.org/XML/1998/namespace")
        (t (let ((u (cdr (assoc prefix *ns-decls* :test #'string=))))
             (unless u (cfail "4" "undeclared namespace prefix ~a" prefix))
             u))))

;;; ---------------------------------------------------------------------------
;;; §5 annotations

(defun parse-annotation-attributes ()
  "Attributes of an annotation; §5: none named xmlns, none twice by EXPANDED
   name (eg1:x and eg2:x collide when both prefixes bind one URI)."
  (let ((seen '()))
    (loop while (and (member (first (tok)) '(:name :qid :cname)) (punct-p "=" (tok2)))
          collect (let* ((tk (next))
                         (key (if (eq (first tk) :cname) (cons (ns-uri (second tk)) (third tk)) (cons "" (second tk)))))
                    (when (and (eq (first tk) :name) (string= (second tk) "xmlns"))
                      (cfail "5" "xmlns is not an annotation attribute"))
                    (when (member key seen :test #'equal) (cfail "5" "annotation attribute ~a repeated" (cdr key)))
                    (push key seen)
                    (next)
                    (cons (if (eq (first tk) :cname) (format nil "~a:~a" (second tk) (third tk)) (second tk))
                          (literal))))))

(defun parse-annotation-element (&optional nested)
  "An annotation element; §5: the outermost may not be in the RELAX NG
   namespace (an element nested inside one may)."
  (let ((tk (next)))
    (unless (member (first tk) '(:name :qid :cname)) (cfail "5" "expected an annotation element name"))
    (let ((name (if (eq (first tk) :cname)
                    (let ((u (ns-uri (second tk))))
                      (when (and (not nested) (equal u +rng-ns+))
                        (cfail "5" "annotation element ~a:~a in the RELAX NG namespace" (second tk) (third tk)))
                      (format nil "~a:~a" (second tk) (third tk)))
                    (second tk))))
      (expect "[")
      (let ((attrs (parse-annotation-attributes)) (kids '()))
        (loop until (punct-p "]")
              do (push (if (eq (first (tok)) :literal) (literal) (parse-annotation-element t)) kids))
        (next)
        ;; an unprefixed annotation element is in NO namespace, not the
        ;; RELAX NG default the serialized root declares
        (apply #'el name (if (eq (first tk) :cname) attrs (cons (cons "xmlns" "") attrs)) (nreverse kids))))))

(defun %el-kids-flat (node) (fourth node))

(defun parse-leading ()
  "(values ATTRS ELEMENTS) from ## documentation and an initial [annotation]."
  (let ((docs '()) (attrs '()) (els '()))
    (loop while (eq (first (tok)) :doc)
          do (setf *uses-annotations* t)
             (push (el "a:documentation" nil (second (next))) docs))
    (when (punct-p "[")
      (next)
      (setf attrs (parse-annotation-attributes))
      (dolist (a attrs)
        (unless (find #\: (car a)) (cfail "5" "annotation attribute ~a needs a prefix" (car a)))
        (when (string= (ns-uri (subseq (car a) 0 (position #\: (car a)))) +rng-ns+)
          (cfail "5" "annotation attribute in the RELAX NG namespace")))
      (loop until (punct-p "]") do (push (parse-annotation-element) els))
      (next))
    (values attrs (append (nreverse docs) (nreverse els)))))

(defun annotate (node attrs els)
  "NODE with ATTRS added and ELS as its initial children (§5.1)."
  (if (and (null attrs) (null els)) node
      (list :el (second node) (append (third node) attrs) (append els (fourth node)))))

(defun parse-follow ()
  (loop while (punct-p ">>") collect (progn (next) (parse-annotation-element))))

;;; ---------------------------------------------------------------------------
;;; Name classes

(defun nc-primary (for-attribute)
  (multiple-value-bind (attrs els) (parse-leading)
    (let* ((tk (tok))
           (node
             (cond
               ((punct-p "(") (next) (prog1 (nc-expr for-attribute) (expect ")")))
               ((punct-p "*") (next) (el "anyName" nil))
               ((eq (first tk) :nsname) (next)
                (let ((u (ns-uri (second tk))))
                  (el "nsName" (if (eq u :inherit) nil (list (cons "ns" u))))))
               ((eq (first tk) :cname) (next)
                (let ((u (ns-uri (second tk))))
                  (el "name" (if (eq u :inherit) nil (list (cons "ns" u))) (third tk))))
               ((member (first tk) '(:name :qid)) (next)
                (el "name" (if for-attribute (list (cons "ns" ""))
                               (if (eq *default-ns* :inherit) nil (list (cons "ns" *default-ns*))))
                    (second tk)))
               (t (cfail "2" "expected a name class, found ~s" tk)))))
      (annotate node attrs els))))

(defun nc-expr (for-attribute)
  "nameClass: primaries joined by | or a single - except; mixing requires
   parentheses (§2)."
  (let ((first (nc-primary for-attribute)))
    (cond
      ((punct-p "-")
       (unless (member (second first) '("anyName" "nsName") :test #'string=)
         (cfail "2" "only * and ns:* take an except"))
       (next)
       (let ((ex (nc-primary for-attribute)))
         (when (punct-p "|") (cfail "2" "| and - mixed without parentheses"))
         (annotate first nil (list (el "except" nil ex)))))
      ((punct-p "|")
       (let ((items (list first)))
         (loop while (punct-p "|") do (next) (push (nc-primary for-attribute) items))
         (when (punct-p "-") (cfail "2" "| and - mixed without parentheses"))
         (apply #'el "choice" nil (nreverse items))))
      (t first))))

(defun name-class (for-attribute)
  (let ((nc (nc-expr for-attribute)))
    (let ((follow (parse-follow))) (values nc follow))))

;;; ---------------------------------------------------------------------------
;;; Patterns

(defun datatype-lib (prefix)
  (cond ((string= prefix "xsd") (or (cdr (assoc "xsd" *dt-decls* :test #'string=)) +xsd-library+))
        (t (or (cdr (assoc prefix *dt-decls* :test #'string=))
               (cfail "4" "undeclared datatypes prefix ~a" prefix)))))

(defun parse-params ()
  (expect "{")
  (prog1 (loop until (punct-p "}")
               collect (multiple-value-bind (attrs els) (parse-leading)
                         (let ((name (identifier-or-keyword)))
                           (expect "=")
                           (annotate (el "param" (list (cons "name" name)) (literal)) attrs els))))
    (next)))

(defparameter *text-only-elements* '("value" "param" "name")
  "Pattern elements whose content is text: §5.1 turns their annotation
   elements into FOLLOWING siblings rather than children.")

(defun primary ()
  "(values NODE FOLLOWING) — FOLLOWING are annotation elements that §5.1
   places after a text-only element."
  (multiple-value-bind (attrs els) (parse-leading)
    (let ((node (primary-bare)))
      (if (member (second node) *text-only-elements* :test #'string=)
          (values (annotate node attrs nil) els)
          (values (annotate node attrs els) nil)))))

(defun primary-bare ()
  (let ((tk (tok)))
    (cond
      ((kw-p "element") (next)
       (multiple-value-bind (nc follow) (name-class nil)
         (expect "{")
         (let ((p (pattern)))
           (expect "}")
           (apply #'el "element" nil nc (append follow (list p))))))
      ((kw-p "attribute") (next)
       (multiple-value-bind (nc follow) (name-class t)
         (expect "{")
         (let ((p (pattern)))
           (expect "}")
           (apply #'el "attribute" nil nc (append follow (list p))))))
      ((kw-p "list") (next) (expect "{") (prog1 (el "list" nil (pattern)) (expect "}")))
      ((kw-p "mixed") (next) (expect "{") (prog1 (el "mixed" nil (pattern)) (expect "}")))
      ((kw-p "parent") (next) (el "parentRef" (list (cons "name" (identifier)))))
      ((kw-p "empty") (next) (el "empty" nil))
      ((kw-p "text") (next) (el "text" nil))
      ((kw-p "notAllowed") (next) (el "notAllowed" nil))
      ((kw-p "external") (next)
       (let* ((href (literal)) (inherit (parse-inherit)))
         (el "externalRef" (append (list (cons "href" href)) inherit))))
      ((kw-p "grammar") (next) (expect "{")
       (let ((content (grammar-content-list "}")))
         (expect "}")
         (apply #'el "grammar" nil content)))
      ((punct-p "(") (next) (prog1 (pattern) (expect ")")))
      ((or (kw-p "string") (kw-p "token") (eq (first tk) :cname)) (datatype-pattern))
      ((eq (first tk) :literal)
       (el "value" (list (cons "datatypeLibrary" "") (cons "type" "token")) (literal)))
      ((member (first tk) '(:name :qid)) (el "ref" (list (cons "name" (identifier)))))
      (t (cfail "2" "expected a pattern, found ~s" tk)))))

(defun datatype-pattern ()
  (let* ((tk (next))
         (lib (if (eq (first tk) :cname) (datatype-lib (second tk)) ""))
         (type (if (eq (first tk) :cname) (third tk) (second tk)))
         (base (list (cons "datatypeLibrary" lib) (cons "type" type))))
    (cond
      ((eq (first (tok)) :literal) (el "value" base (literal)))
      (t (let* ((params (and (punct-p "{") (parse-params)))
                (except (and (punct-p "-") (progn (next) (list (el "except" nil (particle)))))))
           (apply #'el "data" base (append params except)))))))

(defun parse-inherit ()
  "§4: inherit = prefix gives the referenced file's ns; absent, the default
   namespace is inherited."
  (cond ((kw-p "inherit")
         (next) (expect "=")
         (let ((u (ns-uri (identifier-or-keyword))))
           (if (eq u :inherit) nil (list (cons "ns" u)))))
        ((eq *default-ns* :inherit) nil)
        (t (list (cons "ns" *default-ns*)))))

(defun particle ()
  (multiple-value-bind (p after) (primary)
    (loop
      (cond ((punct-p "?") (next) (setf p (el "optional" nil p)))
            ((punct-p "*") (next) (setf p (el "zeroOrMore" nil p)))
            ((punct-p "+") (next) (setf p (el "oneOrMore" nil p)))
            (t (return))))
    (let ((follow (append after (parse-follow))))
      (if follow (values p follow) p))))

(defun pattern (&optional top)
  "Particles joined by one operator throughout: , & or | (§2: no precedence).
   At TOP a lone particle's following annotations have no parent (§5)."
  (let ((items '()) (op nil) (follows nil))
    (flet ((take () (multiple-value-bind (p follow) (particle)
                      (push p items) (when follow (setf follows t)) (dolist (f follow) (push f items)))))
      (take)
      (loop
        (let ((o (cond ((punct-p ",") ",") ((punct-p "&") "&") ((punct-p "|") "|"))))
          (unless o (return))
          (when (and op (string/= op o)) (cfail "2" "~a and ~a mixed without parentheses" op o))
          (setf op o) (next) (take))))
    (when (and top follows (null op)) (cfail "5" "an annotation follows the schema's only pattern"))
    (let ((items (nreverse items)))
      (if (null op)
          (if (= 1 (length items)) (first items) (apply #'el "group" nil items))
          (apply #'el (cond ((string= op ",") "group") ((string= op "&") "interleave") (t "choice")) nil items)))))

;;; ---------------------------------------------------------------------------
;;; Grammar content

(defun assign-method ()
  (cond ((punct-p "=") (next) nil)
        ((punct-p "|=") (next) (list (cons "combine" "choice")))
        ((punct-p "&=") (next) (list (cons "combine" "interleave")))
        (t (cfail "2" "expected =, |= or &=, found ~s" (tok)))))

(defun grammar-content (include-p)
  (multiple-value-bind (attrs els) (parse-leading)
    (let ((tk (tok)))
      (annotate
       (cond
         ((kw-p "start") (next) (let ((c (assign-method))) (el "start" c (pattern))))
         ((kw-p "div") (next) (expect "{")
          (prog1 (apply #'el "div" nil (grammar-content-list "}" include-p)) (expect "}")))
         ((and (kw-p "include") (not include-p)) (next)
          (let* ((href (literal)) (inherit (parse-inherit))
                 (content (when (punct-p "{") (next) (prog1 (grammar-content-list "}" t) (expect "}")))))
            (apply #'el "include" (append (list (cons "href" href)) inherit) content)))
         ;; §5.4: a grammar annotation element
         ((and (member (first tk) '(:name :qid :cname)) (punct-p "[" (tok2)))
          (setf *uses-annotations* t) (parse-annotation-element))
         ((member (first tk) '(:name :qid))
          (let ((name (identifier)) (c (assign-method)))
            (el "define" (cons (cons "name" name) c) (pattern))))
         (t (cfail "2" "expected grammar content, found ~s" tk)))
       attrs els))))

(defun grammar-content-list (close &optional include-p)
  (loop until (or (punct-p close) (eq (first (tok)) :eof) (and (null close) (eq (first (tok)) :eof)))
        collect (grammar-content include-p)))

(defun past-leading (toks)
  "TOKS after any ## lines and one bracketed [annotation]."
  (loop while (eq (first (first toks)) :doc) do (pop toks))
  (when (punct-p "[" (first toks))
    (let ((depth 0))
      (loop for tk = (pop toks) while tk
            do (cond ((punct-p "[" tk) (incf depth))
                     ((punct-p "]" tk) (when (zerop (decf depth)) (return)))))))
  toks)

(defun grammar-content-start-p ()
  "Does the top level continue as grammar content rather than a pattern?
   Decided past any leading annotation, which both may carry."
  (let* ((rest (past-leading *toks*)) (tk (first rest)) (tk2 (second rest)))
    (or (kw-p "start" tk) (kw-p "div" tk) (kw-p "include" tk)
        (and (member (first tk) '(:name :qid :cname)) (punct-p "[" tk2) (not (punct-p "[" tk)))
        (and (member (first tk) '(:name :qid))
             (or (punct-p "=" tk2) (punct-p "|=" tk2) (punct-p "&=" tk2))))))

;;; ---------------------------------------------------------------------------
;;; Top level (§2 topLevel, §4 declarations)

(defun parse-decls ()
  (loop
    (cond
      ((kw-p "namespace")
       (next)
       (let ((prefix (identifier-or-keyword)))
         (expect "=")
         (let ((u (if (kw-p "inherit") (progn (next) :inherit) (literal))))
           (check-ns-binding prefix u)
           (when (assoc prefix *ns-decls* :test #'string=) (cfail "4" "~a declared twice" prefix))
           (push (cons prefix u) *ns-decls*))))
      ((kw-p "default")
       (next)
       (unless (kw-p "namespace") (cfail "2" "expected namespace after default"))
       (next)
       (let ((prefix (unless (punct-p "=") (identifier-or-keyword))))
         (expect "=")
         (let ((u (if (kw-p "inherit") (progn (next) :inherit) (literal))))
           (check-ns-binding prefix u)
           (when prefix
             (when (assoc prefix *ns-decls* :test #'string=) (cfail "4" "~a declared twice" prefix))
             (push (cons prefix u) *ns-decls*))
           (setf *default-ns* u))))
      ((kw-p "datatypes")
       (next)
       (let ((prefix (identifier-or-keyword)))
         (expect "=")
         (let ((u (literal)))
           (when (assoc prefix *dt-decls* :test #'string=) (cfail "4" "datatypes ~a declared twice" prefix))
           (push (cons prefix u) *dt-decls*))))
      (t (return)))))

(defun compact->tree (text)
  "The XML-syntax tree of the compact schema TEXT."
  (let ((*toks* (tokenize text))
        (*ns-decls* nil) (*default-ns* :inherit) (*dt-decls* nil) (*uses-annotations* nil))
    (parse-decls)
    (let ((root (if (or (grammar-content-start-p) (eq (first (tok)) :eof))
                    (apply #'el "grammar" nil (grammar-content-list nil))
                    (pattern t))))
      (unless (eq (first (tok)) :eof) (cfail "2" "unexpected ~s after the schema" (tok)))
      ;; the root carries every declaration, so annotations and QName values
      ;; resolve; the default namespace becomes an inherited ns (§4)
      (list :el (second root)
            (append (list (cons "xmlns" +rng-ns+))
                    (when (or *uses-annotations* t) (list (cons "xmlns:a" +annotations-ns+)))
                    ;; A prefix bound to "" (`namespace p = ""', no
                    ;; namespace) is NOT declared: XML 1.0 has no
                    ;; `xmlns:p=""' (Namespaces in XML §5, No Prefix
                    ;; Undeclaring), and the names it qualifies are
                    ;; already written with ns="" above. Emitted until
                    ;; 2026-10-02, when the scanner began refusing it.
                    (loop for (p . u) in *ns-decls*
                          unless (or (eq u :inherit) (equal u "") (string= p "a") (string= p "xml"))
                            collect (cons (format nil "xmlns:~a" p) u))
                    (unless (eq *default-ns* :inherit) (list (cons "ns" *default-ns*)))
                    (third root))
            (fourth root)))))

;;; ---------------------------------------------------------------------------
;;; Serialization and the entry points

(defun xml-escape (s &optional attribute)
  (with-output-to-string (o)
    (loop for c across s
          do (case c
               (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o)) (#\> (write-string "&gt;" o))
               (#\" (if attribute (write-string "&quot;" o) (write-char c o)))
               (#\Newline (if attribute (write-string "&#10;" o) (write-char c o)))
               (#\Return (write-string "&#13;" o))
               (#\Tab (if attribute (write-string "&#9;" o) (write-char c o)))
               (t (write-char c o))))))

(defun tree->xml (node)
  (with-output-to-string (o)
    (labels ((w (n)
               (if (stringp n)
                   (write-string (xml-escape n) o)
                   (destructuring-bind (name attrs kids) (rest n)
                     (format o "<~a" name)
                     (dolist (a attrs) (format o " ~a=\"~a\"" (car a) (xml-escape (cdr a) t)))
                     (if kids
                         (progn (write-string ">" o) (mapc #'w kids) (format o "</~a>" name))
                         (write-string "/>" o))))))
      (w node))))

(defun compact->xml (text) (tree->xml (compact->tree text)))

(defun compact-root (text)
  "The root element node of TEXT translated to XML and parsed."
  (let ((doc (nav:parse-xml (compact->xml text))))
    (find :element (nav:child-nodes doc) :key #'nav:node-type)))

(defun compile-compact (text &key (base ""))
  "The start pattern of the compact-syntax schema TEXT. *RESOLVER* resolves
   include/external to COMPACT texts here; COMPACT-RESOLVER adapts one that
   returns text."
  (compile-schema (compact-root text) :base base))

(defun compact-resolver (text-resolver)
  "A *RESOLVER* for compact schemas: TEXT-RESOLVER (HREF BASE) -> (values
   TEXT ABS), each referenced compact text translated on the way in."
  (lambda (href base)
    (multiple-value-bind (text abs) (funcall text-resolver href base)
      (if text (values (compact-root text) abs) (values nil abs)))))
