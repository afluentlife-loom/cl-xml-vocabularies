;;;; test/iri/tests.lisp — cl-xml-vocabularies/iri, the one place an IRI is
;;;; minted, checked three ways (narrative iri-minting-2026-10):
;;;;
;;;;   1. CELLS — the encoding, character by character, non-ASCII included
;;;;      (which today's hrefs do not exercise, so without these cells the
;;;;      suite would pass vacuously on exactly the divergence it guards:
;;;;      fn:iri-to-uri encodes non-ASCII, this rule keeps it).
;;;;   2. PARITY — every href the reltable and a changeset actually write is
;;;;      a FIXPOINT of the rule: decoded and re-encoded by IRI:ENCODE it
;;;;      comes back byte for byte. Two other implementations of the rule
;;;;      exist (reltable-complete.xsl's r:href, changeset's %rev); this is
;;;;      what keeps them the same rule.
;;;;   3. JOINS — the probe that motivated the module, now as IRI EQUALITY:
;;;;      the complete reltable's cited sections against the ontology's
;;;;      owl:sameAs (J2), patterns.ttl's :locatedIn against the reltable's
;;;;      files (J3), the citation graph's :inDefinition against the
;;;;      reltable's sites (J4). Before the module the three found 0 by IRI.
;;;;      J3 has a KNOWN-BAD control: patterns.ttl read WITHOUT a base keeps
;;;;      :locatedIn relative, and must join nothing.
;;;;      J5 (2026-10-04): the citation graph's :citesDocumentAnchor —
;;;;      a project document's section as file IRI + heading slug — against
;;;;      the reltable's doc-section targets, both ways; its known-bad: a
;;;;      document the reltable calls untracked carries no IRI in the graph.

(defpackage #:iri-tests
  (:use #:cl)
  (:local-nicknames (#:iri #:cl-xml-vocabularies/iri)
                    (#:rdf #:cl-xml-vocabularies/rdf))
  (:export #:run))

(in-package #:iri-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (label ok &optional detail)
  (if ok (incf *pass*) (incf *fail*))
  (format t "~&  ~:[FAIL~;ok  ~] ~a~@[ — ~a~]~%" ok label detail)
  ok)

(defun root () (asdf:system-source-directory :cl-xml-vocabularies))

(defun percent-decode (s)
  "S with every %XX sequence decoded as UTF-8 octets."
  (let ((octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (out (make-string-output-stream)))
    (flet ((flush ()
             (when (plusp (length octets))
               (write-string (sb-ext:octets-to-string (coerce octets '(vector (unsigned-byte 8))) :external-format :utf-8) out)
               (setf (fill-pointer octets) 0))))
      (loop with i = 0 while (< i (length s))
            do (let ((c (char s i)))
                 (if (and (char= c #\%) (<= (+ i 3) (length s)))
                     (progn (vector-push-extend (parse-integer s :start (1+ i) :end (+ i 3) :radix 16) octets)
                            (incf i 3))
                     (progn (flush) (write-char c out) (incf i)))))
      (flush))
    (get-output-stream-string out)))

(defun fixpoint-p (href)
  "Is HREF the rule's own encoding of what it decodes to? The scheme and
   authority part (rev:repo@commit/, spec:key) holds nothing the rule
   encodes, so the whole string is checked as one."
  (string= href (iri:encode (percent-decode href))))

(defun xpath-strings (expr node)
  (let ((v (cl-xml-vocabularies/eval:evaluate-xpath
            expr :environment (cl-xml-vocabularies/eval:make-environment :context-item node))))
    (mapcar #'princ-to-string (if (listp v) v (list v)))))

(defun turtle-objects (path predicate &key base-iri)
  "The object IRIs (as strings) of PREDICATE in the Turtle file at PATH."
  (with-open-file (s path :external-format :utf-8)
    (let (out)
      (rdf:do-triples (tr (if base-iri (rdf:read-turtle s :base-iri base-iri) (rdf:read-turtle s)))
        (when (string= (princ-to-string (rdf:triple-predicate tr)) predicate)
          (push (princ-to-string (rdf:triple-object tr)) out)))
      out)))

(defun cells ()
  (dolist (c (coerce "\"|^<>\\{}`%[] " 'list))
    (check (format nil "encode ~s → %~2,'0X" c (char-code c))
           (string= (iri:encode (string c)) (format nil "%~2,'0X" (char-code c)))))
  (check "encode a control (TAB) and DEL"
         (and (string= (iri:encode (string #\Tab)) "%09") (string= (iri:encode (string (code-char 127))) "%7F")))
  (check "encode keeps the rest of ASCII a pointer uses: ():*.-_/#@!$&'+,;=~?"
         (let ((s "function(p::*f*)-._/#@!$&'+,;=~?")) (string= (iri:encode s) s)))
  (check "encode KEEPS non-ASCII (an IRI, RFC 3987): function(p::café), §19.3.5"
         (and (string= (iri:encode "function(p::café)") "function(p::café)")
              (string= (iri:encode "§19.3.5") "§19.3.5")))
  (check "a non-ASCII pointer decodes back from its %-encoded UTF-8 form"
         (string= (percent-decode "function(p::caf%C3%A9)") "function(p::café)"))
  (check "… and that %-encoded form is NOT a fixpoint (fn:iri-to-uri's output is refused)"
         (not (fixpoint-p "src/a.lisp#function(p::caf%C3%A9)")))
  (check "definition-ref / definition-iri / file-iri / revision-base"
         (and (string= (iri:definition-ref "src/a b.lisp" "function(p::f)") "src/a%20b.lisp#function(p::f)")
              (string= (iri:file-iri "src/a.lisp") "rev:cl-xml-vocabularies@WORKTREE/src/a.lisp")
              (string= (iri:definition-iri "src/a.lisp" "function(p::f)" :revision "0123abcd")
                       "rev:cl-xml-vocabularies@0123abcd/src/a.lisp#function(p::f)")
              (string= (let ((iri:*revision* "feedface")) (iri:revision-base)) "rev:cl-xml-vocabularies@feedface/")))
  (check "spec-iri: a keyword and a string key mint the same IRI"
         (and (string= (iri:spec-iri :fn-31 "casting-to-union") "spec:fn-31#casting-to-union")
              (string= (iri:spec-iri "fn-31" "casting-to-union") "spec:fn-31#casting-to-union"))))

(defun complete-table ()
  (cl-xml-vocabularies/dom:parse-xml
   (coerce (uiop:symbol-call :reltable-complete :complete) '(simple-array character (*)))))

(defun parity (doc)
  (let* ((hrefs (remove-duplicates (xpath-strings "//@Q{http://www.w3.org/1999/xlink}href/string()" doc) :test #'string=))
         (bad (remove-if #'fixpoint-p hrefs)))
    (check (format nil "every href of the complete reltable is a fixpoint of iri:encode")
           (and hrefs (null bad)) (format nil "~d hrefs~@[, first bad ~a~]" (length hrefs) (first bad))))
  (if (find-package "CHANGESET")
      (let* ((xml (multiple-value-bind (changes b th)
                      (uiop:symbol-call :changeset :changeset "2cca8924" "109d876d" :paths '("tools/rev-uri.lisp"))
                    (uiop:symbol-call :changeset :render changes b th)))
             (hrefs (xpath-strings "//@Q{http://www.w3.org/1999/xlink}href/string()"
                                   (cl-xml-vocabularies/dom:parse-xml (coerce xml '(simple-array character (*))))))
             (bad (remove-if #'fixpoint-p hrefs)))
        (check "every href of a changeset render (2cca8924 → 109d876d) is a fixpoint of iri:encode"
               (and hrefs (null bad)) (format nil "~d hrefs~@[, first bad ~a~]" (length hrefs) (first bad))))
      (check "changeset system loaded for the parity check" nil "CHANGESET package absent")))

(defparameter *j4-known-reltable-gaps*
  '(;; FIVE RETIRED 2026-10-04 (eqname name-symbol and its package,
    ;; clos-navigator attributes, archive placeholder-split-across-runs-p,
    ;; xslt invoke-template-scenario): every one cited only project
    ;; DOCUMENTS (kind doc-section), which reltable-complete did not render;
    ;; it does now (narrative reltable-2026-10). This ledger said so itself.
    ;; STILL A GAP, a second mechanism: this definition's only citation is a
    ;; W3C TEST reference (kind test-id, `W3C guaranteed-streamability'),
    ;; with neither a spec nor a document — a kind the complete table does
    ;; not render (21 such citations, measured the same day)
    "src/xpath-stream/xpath-stream.lisp#type(cl-xml-vocabularies/xpath-stream::streamability-note)")
  "Definitions the citation graph cites that the complete reltable does not
   list — a LEDGER, not an allowance: J4 fails on any miss not listed here,
   and on any entry here that now joins (remove it: the gap closed). Owned by
   the reltable side; told to its session 2026-10-04.")

(defun joins (doc)
  (let* ((base (iri:revision-base))
         (sections (remove-duplicates
                    (xpath-strings "//*:citations//*[@Q{http://www.w3.org/1999/xlink}href[starts-with(., 'spec:') and contains(., '#')]]/@Q{http://www.w3.org/1999/xlink}href/string()" doc)
                    :test #'string=))
         (same-as (append (turtle-objects (merge-pathnames "docs/ontology/specs.ttl" (root)) "http://www.w3.org/2002/07/owl#sameAs")
                          (turtle-objects (merge-pathnames "docs/ontology/anchors.ttl" (root)) "http://www.w3.org/2002/07/owl#sameAs")))
         (minted (remove-if-not (lambda (s) (string= s (iri:spec-iri (subseq s 5 (position #\# s)) (percent-decode (subseq s (1+ (position #\# s)))))))
                                same-as))
         (known (remove-if-not (lambda (s) (member s same-as :test #'string=)) sections))
         (expected (remove-if-not
                    (lambda (s)
                      (let* ((key (subseq s 5 (position #\# s)))
                             (anchor (percent-decode (subseq s (1+ (position #\# s)))))
                             (rows (cdr (assoc key (symbol-value (find-symbol "*DERIVED-SECTION-TITLES*" "CL-XML-VOCABULARIES/SPEC-COHESION"))
                                               :key #'string-downcase :test #'string=))))
                        (find anchor rows :key #'second :test #'string=)))
                    sections)))
    (check "every owl:sameAs in specs.ttl and anchors.ttl is iri:spec-iri of its own key and anchor"
           (and same-as (= (length minted) (length same-as))) (format nil "~d of ~d" (length minted) (length same-as)))
    (check "J2: the reltable's cited sections meet the ontology's by IRI equality — every one the derived tables hold"
           (and expected (subsetp expected known :test #'string=))
           (format nil "~d of ~d cited sections joined (~d held by the derived tables; the literal join found 64)"
                   (length known) (length sections) (length expected))))
  (let* ((patterns (merge-pathnames "docs/ontology/patterns.ttl" (root)))
         (files (remove-duplicates
                 (mapcar (lambda (h) (concatenate 'string (iri:revision-base) h))
                         (xpath-strings "//*:component/@Q{http://www.w3.org/1999/xlink}href/string()" doc))
                 :test #'string=))
         (located (remove-duplicates
                   (turtle-objects patterns "https://afluentlife.com/cl-xml-vocabularies/ontology/locatedIn"
                                   :base-iri (concatenate 'string (iri:revision-base) "docs/ontology/patterns.ttl"))
                   :test #'string=))
         (unbased (turtle-objects patterns "https://afluentlife.com/cl-xml-vocabularies/ontology/locatedIn")))
    (check "J3: every :locatedIn, read with the file's base, is a reltable file IRI"
           (and located (subsetp located files :test #'string=))
           (format nil "~d of ~d" (count-if (lambda (l) (member l files :test #'string=)) located) (length located)))
    (check "J3 known-bad: read WITHOUT a base, :locatedIn stays relative and joins nothing"
           (and unbased (notany (lambda (l) (member l files :test #'string=)) unbased))))
  (let* ((rows (uiop:symbol-call :citation-graph :query
                                 "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
                                  SELECT DISTINCT ?d WHERE { ?c :inDefinition ?d }"))
         (defs (mapcar (lambda (r) (cdr (assoc "d" r :test #'string=))) rows))
         (sites (remove-duplicates
                 (mapcar (lambda (h) (concatenate 'string (iri:revision-base) h))
                         (xpath-strings "//*:citations//*:site/@Q{http://www.w3.org/1999/xlink}href/string()" doc))
                 :test #'string=)))
    (let* ((base (iri:revision-base))
           (missed (mapcar (lambda (d) (subseq d (length base)))
                           (remove-if (lambda (d) (member d sites :test #'string=)) defs)))
           (new (set-difference missed *j4-known-reltable-gaps* :test #'string=))
           (closed (set-difference *j4-known-reltable-gaps* missed :test #'string=)))
      (check "J4: every :inDefinition of the citation graph is a reltable site IRI, but the ledgered gaps"
             (and defs (null new))
             (format nil "~d of ~d join; ~d ledgered~@[; NEW ~{~a~^ ~}~]"
                     (- (length defs) (length missed)) (length defs) (length *j4-known-reltable-gaps*) new))
      (check "J4 ledger: every *J4-KNOWN-RELTABLE-GAPS* entry is still a gap (a closed one must be removed)"
             (null closed) (format nil "~@[closed: ~{~a~^ ~}~]" closed)))))

(defun document-joins (doc)
  "J5: a citation of a project DOCUMENT's section and the reltable's
   doc-section target are one IRI — the document's file IRI and its
   heading's slug. Both ways: the graph's anchors ARE the reltable's
   tracked targets. Known-bad: a document not in the tree (a memory-dir
   design note) has no IRI on either side."
  (let* ((base (iri:revision-base))
         (rows (uiop:symbol-call :citation-graph :query
                                 "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
                                  SELECT ?doc ?f ?a WHERE { ?c :citationKind \"DOC-SECTION\" ; :inDocument ?doc .
                                    OPTIONAL { ?c :citesDocument ?f } OPTIONAL { ?c :citesDocumentAnchor ?a } }"))
         (get (lambda (r k) (cdr (assoc k r :test #'string=))))
         (anchors (remove-duplicates (remove nil (mapcar (lambda (r) (funcall get r "a")) rows)) :test #'string=))
         (files (remove-duplicates (remove nil (mapcar (lambda (r) (funcall get r "f")) rows)) :test #'string=))
         ;; the documents the RELTABLE calls untracked — not the graph's own
         ;; predicate, so the known-bad cannot agree with itself
         (outside (xpath-strings "//*:section[@state = 'untracked']/@document/string()" doc))
         (untracked (remove-if-not (lambda (r)
                                     (member (string-trim "\"\\" (princ-to-string (funcall get r "doc"))) outside
                                             :test #'string=))
                                   rows))
         (targets (remove-duplicates
                   (mapcar (lambda (h) (concatenate 'string base h))
                           (xpath-strings "//*:section[ends-with(@Q{http://www.w3.org/1999/xlink}role, 'doc-section')][@Q{http://www.w3.org/1999/xlink}href]/@Q{http://www.w3.org/1999/xlink}href/string()" doc))
                   :test #'string=)))
    (check "J5: the citation graph's :citesDocumentAnchor IRIs ARE the reltable's doc-section targets (both ways)"
           (and anchors (null (set-exclusive-or anchors targets :test #'string=)))
           (format nil "~d anchors, ~d targets~@[; graph only ~{~a~^ ~}~]~@[; reltable only ~{~a~^ ~}~]"
                   (length anchors) (length targets)
                   (set-difference anchors targets :test #'string=) (set-difference targets anchors :test #'string=)))
    (check "J5: every :citesDocument is the file of a reltable doc-section target"
           (and files (every (lambda (f) (find-if (lambda (tg) (uiop:string-prefix-p (concatenate 'string f "#") tg)) targets)) files))
           (format nil "~d documents" (length files)))
    (check "J5 known-bad: a cited document outside the tree carries no IRI"
           (and untracked (notany (lambda (r) (or (funcall get r "f") (funcall get r "a"))) untracked))
           (format nil "~d untracked doc-section citations" (length untracked)))))

(defun run ()
  "(values PASS FAIL)."
  (setf *pass* 0 *fail* 0)
  (cells)
  (let ((doc (complete-table)))
    (parity doc)
    (joins doc)
    (document-joins doc))
  (format t "~&  iri: ~d pass, ~d fail~%" *pass* *fail*)
  (values *pass* *fail*))
