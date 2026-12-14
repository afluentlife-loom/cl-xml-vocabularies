;;;; scaffold-differential.lisp — the scaffold against cxml-stp, over
;;;; the W3C tree on disk.
;;;;
;;;; The Swift scaffold was gated by parsing 2,986 corpus documents
;;;; with both loaders and comparing node by node; its first run found
;;;; two scanner bugs and one Foundation bug. This is the same gate
;;;; for the CL port, against cxml — a stricter oracle than XMLParser,
;;;; and one that RESOLVES DTD-defined entities, which the scaffold
;;;; refuses by design (those files count as refusals, not failures).
;;;;
;;;; Comparison is through the NAVIGATOR on both sides, from the
;;;; document element down — prolog representation differs between
;;;; backends and is not what the scaffold is for.

(unless (find-package "CL-XML-VOCABULARIES/DOM")
  (asdf:load-system "cl-xml-vocabularies/dom"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; The oracle side parses with cxml-stp and reads it through the STP
;; navigator backend: declared here since 2026-10-02, when /impl stopped
;; bringing cxml-stp (narrative/stp-out-of-core-2026-10).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp"))

;; CORPUS-CACHE:CORPUS-ROOT below must be readable: this file is LOADed,
;; not a component of a system that could declare the dependency.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(defpackage #:scaffold-differential
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export #:check #:check-well-formedness #:compare-trees))

(in-package #:scaffold-differential)

(defvar *element-content-whitespace* 0
  "Elements COMPARE-TREES accepted as differing only by element-only
   content's whitespace — reported by CHECK, so the allowance is seen.")

(defun compare-trees (a b path)
  "The first difference between two navigator subtrees, or NIL."
  (let ((ta (nav:node-type a)) (tb (nav:node-type b)))
    (unless (eq ta tb) (return-from compare-trees
                         (format nil "~A: kind ~A vs ~A" path ta tb)))
    (when (member ta '(:element :attribute :processing-instruction))
      (unless (equal (nav:local-name a) (nav:local-name b))
        (return-from compare-trees
          (format nil "~A: name ~S vs ~S" path (nav:local-name a) (nav:local-name b))))
      (unless (equal (or (nav:namespace-uri a) "") (or (nav:namespace-uri b) ""))
        (return-from compare-trees
          (format nil "~A/~A: uri ~S vs ~S" path (nav:local-name a)
                  (nav:namespace-uri a) (nav:namespace-uri b)))))
    (when (member ta '(:text :comment :attribute :processing-instruction))
      (unless (equal (nav:string-value a) (nav:string-value b))
        (return-from compare-trees
          (format nil "~A: value ~S vs ~S" path
                  (subseq (nav:string-value a) 0 (min 40 (length (nav:string-value a))))
                  (subseq (nav:string-value b) 0 (min 40 (length (nav:string-value b))))))))
    (when (eq ta :element)
      ;; Attributes as sets — cxml's order is its own; the scaffold's
      ;; is the source's, and source order is the truth this oracle
      ;; cannot hold it to.
      (flet ((key (n) (format nil "~A|~A|~A" (or (nav:namespace-uri n) "")
                              (nav:local-name n) (nav:string-value n))))
        (let ((ka (sort (mapcar #'key (nav:attributes a)) #'string<))
              (kb (sort (mapcar #'key (nav:attributes b)) #'string<)))
          (unless (equal ka kb)
            (return-from compare-trees
              (format nil "~A/~A: attributes ~S vs ~S" path (nav:local-name a)
                      ka kb)))))
      ;; Children compared with adjacent text COALESCED on both sides.
      ;; cxml-stp reports text split at entity boundaries — a SAX
      ;; artifact its builder never merges — while the scaffold builds
      ;; one node per run, which is what the XDM defines. The
      ;; comparison is of the DATA MODEL, not of either backend's
      ;; representation of it.
      (let ((ca (coalesce-text (nav:child-nodes a)))
            (cb (coalesce-text (nav:child-nodes b))))
        ;; ELEMENT-ONLY CONTENT, the one place the trees differ on
        ;; purpose: the scaffold drops whitespace text in an element its
        ;; DTD declares element-only (XSLT 3.0 §4.3, the Infoset's
        ;; [element content whitespace]; SaxonJ-HE 13.0 likewise), and
        ;; cxml-stp keeps it. Accepted only in that exact shape — no text
        ;; at all on the scaffold side, only whitespace runs on cxml's —
        ;; and COUNTED, so the verdict says how often it was used.
        (when (and (/= (length ca) (length cb))
                   (notany #'consp ca)
                   (some #'consp cb)
                   (every (lambda (y)
                            (or (not (consp y))
                                (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                       (cdr y))))
                          cb))
          (setf cb (remove-if #'consp cb))
          (incf *element-content-whitespace*))
        (unless (= (length ca) (length cb))
          (return-from compare-trees
            (format nil "~A/~A: ~D children vs ~D" path (nav:local-name a)
                    (length ca) (length cb))))
        (loop for x in ca for y in cb for k from 0
              for difference
                = (if (and (consp x) (consp y))
                      (unless (equal (cdr x) (cdr y))
                        (format nil "~A/~A[~D]: text ~S vs ~S"
                                path (nav:local-name a) k
                                (subseq (cdr x) 0 (min 40 (length (cdr x))))
                                (subseq (cdr y) 0 (min 40 (length (cdr y))))))
                      (if (or (consp x) (consp y))
                          (format nil "~A/~A[~D]: text vs ~A" path
                                  (nav:local-name a) k
                                  (nav:node-type (if (consp x) y x)))
                          (compare-trees
                           x y (format nil "~A/~A[~D]" path (nav:local-name a) k))))
              when difference do (return-from compare-trees difference))))
    nil))

(defun coalesce-text (children)
  "Nodes, except that runs of adjacent text become (:text . string)."
  (let ((out '()) (run '()))
    (flet ((flush ()
             (when run
               (push (cons :text (apply #'concatenate 'string (nreverse run))) out)
               (setf run '()))))
      (dolist (child children)
        (if (eq (nav:node-type child) :text)
            (push (nav:string-value child) run)
            (progn (flush) (push child out))))
      (flush))
    (nreverse out)))

(defun xml-files (&key (limit nil) (stride 1))
  "Every STRIDEth file, up to LIMIT. The GATE samples with a stride so
   its subset spans the whole tree's variety rather than the
   alphabet's first corner, and stays inside the default heap — the
   full run (stride 1, no limit) is the on-demand form and needs the
   survey's heap, for the same cumulative-pressure reason the survey
   script exists."
  (let* ((root (corpus-cache:corpus-root :xslt30-test))
         (files (directory (merge-pathnames "**/*.xml" root)))
         (strided (if (> stride 1)
                      (loop for f in files for k from 0
                            when (zerop (mod k stride)) collect f)
                      files)))
    (if limit (subseq strided 0 (min limit (length strided))) strided)))

;;; ---------------------------------------------------------------
;;; Prolog/epilog well-formedness, against the same oracle.
;;;
;;; The corpus sweep above cannot reach these. It asks cxml FIRST and
;;; only asks the scaffold about files cxml accepted, so every input
;;; where cxml refuses and the scaffold does not is invisible to it —
;;; which is exactly the shape of `document ::= prolog element Misc*`
;;; violations. A zero-byte file parsed clean into a document whose
;;; DOCUMENT-ELEMENT was NIL for as long as the scaffold has existed,
;;; with a 2,446/2,446 differential standing green over it.
;;;
;;; So: hand-chosen sources spanning the production's three clauses,
;;; each one's expected verdict taken from cxml rather than written
;;; down here, plus the invariant no oracle is needed for — an
;;; ACCEPTED document has a document element.

(defparameter *well-formedness-probes*
  '(;; zero document elements — the clause that was never checked
    "" "   " "<?xml version='1.0'?>" "<!-- c -->"
    "<?xml version='1.0'?><!-- c --> " "<!DOCTYPE a>" "<?pi?>"
    ;; exactly one — the controls, so agreement can't be reached by
    ;; refusing everything
    "<a/>" "<!-- c --><a/><!-- d -->" "<?xml version='1.0'?><a/>"
    "<a>t</a>"
    ;; more than one, or junk in the epilog
    "<a/><b/>" "<a/>trailing" "<a>" "<a></b>")
  "Sources spanning `document ::= prolog element Misc*`. Expected
   verdicts are not recorded here — cxml supplies them.")

(defparameter *line-end-probes*
  (flet ((doc (version eol)
           (format nil "<?xml version='~a'?>~a<r a='x~ay'>x~ay<b/>~a</r>~a"
                   version eol eol eol eol eol)))
    (let ((cr (string #\Return)) (crlf (coerce '(#\Return #\Newline) 'string))
          (nel (string (code-char #x85))) (ls (string (code-char #x2028))))
      (list (doc "1.0" crlf) (doc "1.0" cr) (doc "1.1" crlf) (doc "1.1" cr)
            ;; NEL and LS in content and an attribute only: in a 1.0
            ;; prolog they are not S, and both parsers refuse — no c14n
            ;; compared (what internal record of 2026-11-14 S3's falsification found)
            (format nil "<r a='x~ay'>x~ay</r>" nel nel)
            (format nil "<r a='x~ay'>x~ay</r>" ls ls)
            (format nil "<r>x~a~ay</r>" cr crlf))))
  "internal record of 2026-11-14: XML 1.0 §2.11 line ends — CR LF and a lone CR, in text, in an
   attribute value and as prolog / epilog white space, under 1.0 and 1.1 —
   and a 1.0 NEL and LS, which are no line ends in 1.0. Run by
   CHECK-WELL-FORMEDNESS, CHECK-ENTITY-EXPANSION and CHECK-ENTITY-TREES,
   the oracle reading OCTETS (ORACLE-OCTETS): on a Lisp string cxml keeps
   the CR, so these probes are what would fail if the oracle read strings
   again. NOT HERE: 1.1's NEL, CR NEL and LS line ends — cxml applies 1.0's
   §2.11 only, so it would be the one in the wrong; the scaffold's 1.1
   line ends are pinned by xqueryx-tests (X11, internal record of 2026-11-14).")

;;; ---------------------------------------------------------------
;;; DTD internal-subset general entities (§4), against the same
;;; oracle — and this pair of lists is the point of the section.
;;;
;;; AGREEMENT probes assert the scaffold and cxml reach the same
;;; verdict AND, when both accept, produce byte-identical Canonical
;;; XML. Verdict alone is far too weak here: an expander that dropped
;;; the replacement text entirely would "accept" every one of these.
;;;
;;; DIVERGENCE probes are the cases where the scaffold deliberately
;;; refuses what cxml accepts. Writing them down as expected
;;; divergence is the whole reason they are safe to have: a silent
;;; divergence is indistinguishable from a bug, and a divergence that
;;; later disappears because someone "fixed" it should fail this
;;; suite and make them read the reason.

(defparameter *entity-agreement-probes*
  '(;; the ordinary case, in content and in an attribute value
    "<!DOCTYPE r [<!ENTITY e \"x\">]><r a=\"&e;\">&e;</r>"
    ;; a name of 11+ characters — unreferenceable until the semicolon
    ;; scan stopped being capped at 12 bytes (`&hsize2space;` in the
    ;; DocBook corpus is exactly this shape)
    "<!DOCTYPE r [<!ENTITY hsize2space \"7.5pt\">]><r>&hsize2space;</r>"
    ;; nesting: one entity referencing others
    "<!DOCTYPE r [<!ENTITY a \"A\"><!ENTITY b \"&a;&a;\">]><r>&b;</r>"
    ;; §4.5 two-stage rule: &#38; resolves when the DECLARATION is
    ;; read, leaving &#60; to resolve when the entity is INCLUDED, so
    ;; the result is a literal `<` in the text. Get either stage wrong
    ;; and this probe says so.
    "<!DOCTYPE r [<!ENTITY e \"a &#38;#60; b\">]><r>&e;</r>"
    ;; predefined and character references still work alongside
    "<!DOCTYPE r [<!ENTITY e \"&amp;&#65;\">]><r>&e;</r>"
    ;; first declaration wins (§4.2)
    "<!DOCTYPE r [<!ENTITY e \"first\"><!ENTITY e \"second\">]><r>&e;</r>"
    ;; declarations the subset parser must step over without tripping.
    ;; A PI is deliberately NOT in this one — see
    ;; CHECK-DTD-PI-DIVERGENCE below, which pins that separately
    ;; because it is a difference of opinion about the Infoset rather
    ;; than a question about entities.
    "<!DOCTYPE r [<!-- c --><!ELEMENT r ANY><!ENTITY e \"v\">]><r>&e;</r>"
    ;; a `>` inside the literal must not end the declaration
    "<!DOCTYPE r [<!ENTITY e \"a>b\">]><r>&e;</r>"
    ;; WFC No Recursion — direct and indirect
    "<!DOCTYPE r [<!ENTITY e \"&e;\">]><r>&e;</r>"
    "<!DOCTYPE r [<!ENTITY a \"&b;\"><!ENTITY b \"&a;\">]><r>&a;</r>"
    ;; WFC Entity Declared
    "<!DOCTYPE r []><r>&nope;</r>"
    "<r>&nope;</r>"
    ;; WFC No < in Attribute Value, arriving via an entity
    "<!DOCTYPE r [<!ENTITY e \"<oops>\">]><r a=\"&e;\"/>"
    ;; MARKUP in replacement text, via the input-source stack. The
    ;; entity contributes ELEMENTS, so these compare canonical output
    ;; and not merely verdicts.
    "<!DOCTYPE r [<!ENTITY e \"<b>x</b>\">]><r>&e;</r>"
    ;; text before and after, which must MERGE with the entity's own
    ;; text into single text nodes rather than splitting at the
    ;; boundary — invisible to c14n, which is why the tree probes
    ;; below matter too.
    "<!DOCTYPE r [<!ENTITY e \"a<b/>c\">]><r>x&e;y</r>"
    ;; an element from one entity nested inside an element from another
    "<!DOCTYPE r [<!ENTITY i \"<c/>\"><!ENTITY a \"<x>&i;</x>\">]><r>&a;</r>"
    ;; a namespace DECLARED inside an entity, still in scope while a
    ;; nested entity is scanned — the case that forces scope entries to
    ;; carry the buffer they were captured in
    "<!DOCTYPE r [<!ENTITY i \"<c/>\"><!ENTITY a \"<x xmlns='u'>&i;</x>\">]><r>&a;</r>"
    "<!DOCTYPE r [<!ENTITY e \"<p:b xmlns:p='u'>x</p:b>\">]><r>&e;</r>"
    ;; attributes, comments and PIs carried in by an entity
    "<!DOCTYPE r [<!ENTITY e \"<b at='v'/>\">]><r>&e;</r>"
    "<!DOCTYPE r [<!ENTITY e \"<b><!--c--><?p d?>t</b>\">]><r>&e;</r>"
    ;; UNBALANCED: an element opened in an entity and not closed there.
    ;; WFC parsed-entities-must-be-well-formed; cxml calls it bad
    ;; nesting. Both refuse.
    "<!DOCTYPE r [<!ENTITY e \"<b>\">]><r>&e;</r>"
    ;; Declared but never referenced affects nothing and both accept,
    ;; which is why the refusal is at reference time, not declaration
    ;; time.
    "<!DOCTYPE r [<!ENTITY e \"<b/>\"><!ENTITY f \"ok\">]><r>&f;</r>"
    ;; Divergences until 2026-09-24, when the DTD began to be read whole
    ;; (src/dom/dtd.lisp): a parameter entity, and an external entity
    ;; declared and never referenced.
    "<!DOCTYPE r [<!ENTITY % p \"v\"><!ELEMENT r ANY>]><r/>"
    "<!DOCTYPE r [<!ENTITY e SYSTEM \"other.ent\">]><r/>"
    ;; A parameter entity USED: its replacement declares a general one.
    "<!DOCTYPE r [<!ENTITY % d \"<!ENTITY g 'from a PE'>\">%d;]><r>&g;</r>")
  "Cases where the scaffold must match cxml exactly — same verdict,
   and same Canonical XML when both accept.")

(defparameter *entity-divergence-probes*
  '()
  "(SOURCE . WHY) — the scaffold refuses, cxml accepts, on purpose.
   EMPTY since 2026-09-24: the two it held — a parameter entity, an
   external entity — are read now (narrative dtd-features-2026-09) and
   moved to *ENTITY-AGREEMENT-PROBES*, where cxml answers them too.
   Billion-laughs is deliberately NOT here: it needs a large source and
   is checked by CHECK-ENTITY-BUDGET, which also proves cxml expands
   it, i.e. that the divergence is real rather than assumed.")

(defun canonical-or-refused (source)
  "(values :accepted c14n) or (values :refused nil) for the scaffold."
  (let ((h (nav:make-c14n-handler)))
    (handler-case
        (progn (nav:scaffold-emit-events
                (sb-ext:string-to-octets source :external-format :utf-8) h)
               ;; the c14n is UTF-8 octets: decoded, not one char an octet
               ;; (internal record of 2026-11-14: a NEL compared as "Â" plus U+0085)
               (values :accepted (sb-ext:octets-to-string
                                  (coerce (nav:c14n-result h) '(vector (unsigned-byte 8)))
                                  :external-format :utf-8)))
      (error () (values :refused nil)))))

(defun oracle-octets (source)
  "SOURCE as the UTF-8 octets the cxml oracle reads (internal record of 2026-11-14). cxml's
   parse of a Lisp STRING applies no end-of-line handling (XML 1.0 §2.11):
   a CR LF stays CR LF, so against the scaffold, which reads a string as
   its octets, every line end would be a false difference. Its octet path
   applies 1.0's §2.11 — not 1.1's NEL / LS, which no oracle probe holds."
  (sb-ext:string-to-octets source :external-format :utf-8))

(defun cxml-canonical-or-refused (source)
  (handler-case
      (let ((d (cxml:parse (oracle-octets source) (cxml-stp:make-builder))))
        (values :accepted (nav:stp-to-c14n-string d)))
    (error () (values :refused nil))))

(defun check-entity-expansion (&key (verbose t))
  "(values pass fail). Entity handling against cxml — verdicts AND
   canonical output — plus the documented divergences and the
   expansion budget."
  (let ((agreed 0) (samples '()))
    (dolist (source (append *entity-agreement-probes* *line-end-probes*))
      (multiple-value-bind (ours c14n-ours) (canonical-or-refused source)
        (multiple-value-bind (theirs c14n-theirs) (cxml-canonical-or-refused source)
          (cond
            ((not (eq ours theirs))
             (push (format nil "~S: cxml ~(~A~), scaffold ~(~A~)" source theirs ours)
                   samples))
            ((and (eq ours :accepted) (not (string= c14n-ours c14n-theirs)))
             (push (format nil "~S: c14n differs~%      scaffold ~S~%      cxml     ~S"
                           source c14n-ours c14n-theirs)
                   samples))
            (t (incf agreed))))))
    (dolist (entry *entity-divergence-probes*)
      (destructuring-bind (source . why) entry
        (let ((ours (canonical-or-refused source))
              (theirs (cxml-canonical-or-refused source)))
          (cond
            ((not (eq ours :refused))
             (push (format nil "~S: expected refusal (~A), got ~(~A~)" source why ours)
                   samples))
            ;; If cxml ever starts refusing these too, the divergence
            ;; has evaporated and the note above is stale — worth being
            ;; told rather than left describing a difference that is no
            ;; longer there.
            ((not (eq theirs :accepted))
             (push (format nil "~S: divergence is stale — cxml now refuses it too" source)
                   samples))
            (t (incf agreed))))))
    (multiple-value-bind (p f) (check-entity-budget)
      (incf agreed p)
      (dolist (s f) (push s samples)))
    (multiple-value-bind (p f) (check-dtd-pi-divergence)
      (incf agreed p)
      (dolist (s f) (push s samples)))
    (multiple-value-bind (p f) (check-undefined-entity-names-it)
      (incf agreed p)
      (dolist (s f) (push s samples)))
    (multiple-value-bind (p f) (check-entity-trees)
      (incf agreed p)
      (dolist (s f) (push s samples)))
    (when verbose
      (format t "~&~%  ---- scaffold DTD entities vs cxml ----~%")
      (format t "  ~D agreement + ~D divergence probes, ~D ok~%"
              (length *entity-agreement-probes*)
              (length *entity-divergence-probes*) agreed)
      (dolist (s (reverse samples)) (format t "    ~A~%" s)))
    (values agreed (length samples))))

(defun check-entity-trees ()
  "(values pass failure-samples). The entity agreement probes through
   the TREE builder, compared against cxml with COMPARE-TREES.

   Not redundant with the canonical-output probes, which run the EVENT
   path. Two reasons, and the second is the one that matters:

     - the tree path records NAME and VALUE spans into columns, and a
       span captured inside an entity's buffer has to be copied into
       SD-DECODED to survive; the event path never stores anything and
       so cannot fail that way.
     - TEXT-NODE MERGING is invisible to Canonical XML. `x&e;y` with a
       text entity must be ONE text node, but three adjacent text nodes
       serialise to exactly the same bytes, so a c14n comparison would
       pass either way. COMPARE-TREES sees the node structure.

   Any probe both parsers refuse is skipped rather than counted — the
   verdict agreement for those is already asserted elsewhere."
  (let ((pass 0) (failures '()))
    (dolist (source (append *entity-agreement-probes* *line-end-probes*))
      (let ((old (handler-case (cxml:parse (oracle-octets source) (cxml-stp:make-builder))
                   (error () nil)))
            (new (handler-case (nav:scaffold-parse source) (error () nil))))
        (when (and old new)
          (let ((difference (handler-case
                                (compare-trees (nav:document-element new)
                                               (stp:document-element old) "")
                              (error (e) (format nil "compare error: ~A" e)))))
            (if difference
                (push (format nil "~S: ~A" source difference) failures)
                (incf pass))))))
    (values pass failures)))

(defun check-undefined-entity-names-it ()
  "(values pass failure-samples). An undefined-entity refusal must NAME
   the entity, and must distinguish `malformed` from `not standalone`.

   The same lesson as CHECK-REFUSAL-NAMES-FILE, one layer down.
   \"undefined entity at byte 1505\" is true and useless: the reader
   cannot tell whether the document is broken or merely relies on a DTD
   this scanner does not fetch. The corpus case is XHTML's &nbsp; in
   adminUsersTest.xml, which is the second kind — cxml refuses it too,
   by trying to fetch the DTD over HTTP and failing, so the verdicts
   agree and only the explanation was missing."
  (let ((failures '()) (pass 0))
    ;; No DTD at all: a plain well-formedness error, and the name is
    ;; the whole of what the reader needs.
    (let ((report (handler-case (progn (nav:scaffold-parse "<r>&nope;</r>") nil)
                    (error (c) (princ-to-string c)))))
      (cond ((null report) (push "undeclared entity accepted" failures))
            ((not (search "nope" report))
             (push (format nil "refusal does not name the entity: ~A" report) failures))
            (t (incf pass))))
    ;; With an external subset the diagnosis is different, and saying
    ;; which one it is IS the fix — so it is asserted, not assumed. The
    ;; subset one this reader never fetches (http:): a RELATIVE literal with
    ;; no base is refused by name since internal record of 2026-11-22 (decision of 2026-11-22).
    (let ((report (handler-case
                      (progn (nav:scaffold-parse
                              "<!DOCTYPE r SYSTEM \"http://example.invalid/nope.dtd\"><r>&nbsp;</r>")
                             nil)
                    (error (c) (princ-to-string c)))))
      (cond ((null report) (push "undeclared entity accepted (external subset)" failures))
            ((not (and (search "nbsp" report) (search "external subset" report)))
             (push (format nil "refusal does not explain the external subset: ~A" report)
                   failures))
            (t (incf pass))))
    (values pass failures)))

(defun check-dtd-pi-divergence ()
  "(values pass failure-samples). A processing instruction inside the
   DTD internal subset: cxml surfaces it as a document-level PI, the
   scaffold does not emit it at all.

   PRE-EXISTING, and not a consequence of entity support — the old
   scanner skipped the whole DOCTYPE by bracket depth and so never
   emitted anything found inside it either. It surfaced now only
   because supporting entities meant writing probes that put other
   declarations beside them.

   The scaffold's behaviour is the defensible one: XML Infoset places
   PIs from the internal subset in the document type declaration
   information item's [children], not the document information item's,
   so they are not siblings of the document element and Canonical XML
   has no place to put them. cxml reports them through the ordinary
   SAX processing-instruction callback, which is where the difference
   comes from.

   Pinned rather than fixed, and pinned in BOTH directions: if the
   scaffold ever starts emitting them, or cxml ever stops, this says
   so instead of letting an unexamined difference drift."
  (let ((source "<!DOCTYPE r [<?pi?><!ELEMENT r ANY>]><r/>")
        (failures '()) (pass 0))
    (multiple-value-bind (ours c14n-ours) (canonical-or-refused source)
      (multiple-value-bind (theirs c14n-theirs) (cxml-canonical-or-refused source)
        (cond
          ((not (and (eq ours :accepted) (eq theirs :accepted)))
           (push (format nil "DTD-PI probe: scaffold ~(~A~), cxml ~(~A~) — expected both to accept"
                         ours theirs)
                 failures))
          ;; cxml's document-level PI precedes the document element, so
          ;; its canonical form carries Canonical XML 1.1 §2.3's `trailing
          ;; #xA ... after the closing PI symbol for PI children of the
          ;; root node with a lesser document order than the document
          ;; element' (the canonicalizer wrote none until X40a-5,
          ;; 2026-10-16; the divergence itself is unchanged)
          ((and (string= c14n-ours "<r></r>")
                (string= c14n-theirs (format nil "<?pi?>~%<r></r>")))
           (incf pass))
          (t (push (format nil "DTD-PI divergence changed shape:~%      scaffold ~S~%      cxml     ~S"
                           c14n-ours c14n-theirs)
                   failures)))))
    (values pass failures)))

(defun check-entity-budget ()
  "(values pass failure-samples). The billion-laughs defence.

   Eight levels of ten-fold nesting: 10^8 bytes if expanded, from 400
   bytes of source. Nothing here is recursive, so a recursion check
   cannot see it and a depth cap set anywhere sane will not either —
   only a budget on total expanded output does, which is why the
   scanner carries one.

   This also ASSERTS THAT CXML EXPANDS IT, so the divergence is
   measured rather than assumed. If that ever stops being true the
   probe says so instead of quietly passing."
  (let* ((decls (with-output-to-string (s)
                  (write-string "<!ENTITY l0 \"aaaaaaaaaa\">" s)
                  (loop for level from 1 to 8
                        do (format s "<!ENTITY l~D \"~{~A~}\">" level
                                   (loop repeat 10
                                         collect (format nil "&l~D;" (1- level)))))))
         (source (format nil "<!DOCTYPE r [~A]><r>&l8;</r>" decls))
         (failures '())
         (pass 0))
    (if (eq (canonical-or-refused source) :refused)
        (incf pass)
        (push "billion-laughs: scaffold ACCEPTED a 10^8-byte expansion" failures))
    ;; The other half: a document that merely LOOKS like the attack but
    ;; stays inside the budget must still parse, or the defence is just
    ;; a refusal of nested entities.
    (let ((benign "<!DOCTYPE r [<!ENTITY a \"xxxxxxxxxx\"><!ENTITY b \"&a;&a;&a;\"><!ENTITY c \"&b;&b;&b;\">]><r>&c;</r>"))
      (multiple-value-bind (verdict c14n) (canonical-or-refused benign)
        (if (and (eq verdict :accepted) (= (length c14n) (+ 7 90)))
            (incf pass)
            (push (format nil "benign nesting rejected or wrong length: ~(~A~) ~S"
                          verdict c14n)
                  failures))))
    (values pass failures)))

(defun verdict (thunk)
  (handler-case (progn (funcall thunk) :accepted)
    (error () :refused)))

(defun check-refusal-names-file ()
  "Returns (values pass failure-samples). Parses a zero-byte file —
   the exact input that started this — and requires the condition's
   report to name it."
  (uiop:with-temporary-file (:pathname path :type "xml")
    (let ((report (handler-case (progn (nav:scaffold-parse path) nil)
                    (error (c) (princ-to-string c)))))
      (cond ((null report)
             (values 0 (list "zero-byte file: accepted, expected refusal")))
            ((search (pathname-name path) report) (values 1 '()))
            (t (values 0 (list (format nil "refusal does not name the file: ~A"
                                       report))))))))

(defun check-well-formedness (&key (verbose t))
  "The scaffold's prolog/epilog verdicts against cxml's, plus the
   rootless-document invariant. Returns (values pass fail)."
  (let ((agreed 0) (samples '()))
    (dolist (source (append *well-formedness-probes* *line-end-probes*))
      (let* ((oracle (verdict (lambda () (cxml:parse (oracle-octets source)
                                                     (cxml-stp:make-builder)))))
             (doc nil)
             (ours (verdict (lambda () (setf doc (nav:scaffold-parse source))))))
        (cond ((not (eq oracle ours))
               (push (format nil "~S: cxml ~(~A~), scaffold ~(~A~)"
                             source oracle ours)
                     samples))
              ;; Accepting is not enough: what the bug produced was an
              ;; ACCEPTED document with nothing in it.
              ((and (eq ours :accepted) (null (nav:document-element doc)))
               (push (format nil "~S: accepted with no document element" source)
                     samples))
              (t (incf agreed)))))
    ;; A refusal from a FILE parse names the file. The byte offset
    ;; alone was what made the original report unactionable: nineteen
    ;; identical "no document element at byte 0" lines, none of them
    ;; saying which of 29,000 corpus files had produced them.
    (multiple-value-bind (named-pass named-fail) (check-refusal-names-file)
      (incf agreed named-pass)
      (dolist (s named-fail) (push s samples)))
    ;; DTD entity handling rides along here so the gate picks it up
    ;; through the same entry point as the prolog/epilog probes.
    (multiple-value-bind (ent-pass ent-fail) (check-entity-expansion :verbose verbose)
      (incf agreed ent-pass)
      (dotimes (k ent-fail) (push "entity probe failure (detail above)" samples)))
    (when verbose
      (format t "~&~%  ---- scaffold prolog/epilog vs cxml ----~%")
      (format t "  ~D probes, ~D agreed~%"
              (1+ (length *well-formedness-probes*)) agreed)
      (dolist (s (reverse samples)) (format t "    ~A~%" s)))
    (values agreed (length samples))))

(defun check (&key (verbose t) (limit nil) (stride 1))
  "Returns (values pass fail) for the gate: FAIL counts real tree
   disagreements only — refusals of either parser are tallied but are
   not failures (DTD entities, non-UTF-8 encodings). The prolog/epilog
   probes are folded in, since a corpus sweep gated on cxml accepting
   first is structurally blind to them."
  (let ((compared 0) (agreed 0) (scaffold-refused 0) (cxml-refused 0)
        (samples '()))
    (setf *element-content-whitespace* 0)
    (dolist (file (xml-files :limit limit :stride stride))
      (let ((old (handler-case
                     (cxml:parse file (cxml-stp:make-builder))
                   (error () nil))))
        (if (null old)
            (incf cxml-refused)
            (let ((new (handler-case (nav:scaffold-parse file)
                         (error () nil))))
              (if (null new)
                  (incf scaffold-refused)
                  (let* ((old-root (stp:document-element old))
                         (new-root (nav:document-element new)))
                    (incf compared)
                    ;; Lazy strings can still fail to decode here for
                    ;; inputs whose bytes lie about their declaration —
                    ;; a compare-time refusal, counted as one.
                    (let ((difference
                            (handler-case
                                (and old-root new-root
                                     (compare-trees new-root old-root ""))
                              (error (e)
                                (format nil "decode during compare: ~A" e)))))
                      (cond ((and old-root (null new-root))
                             (when (< (length samples) 8)
                               (push (format nil "~A: no document element" file)
                                     samples)))
                            (difference
                             (when (< (length samples) 8)
                               (push (format nil "~A: ~A" (file-namestring file)
                                             difference)
                                     samples)))
                            (t (incf agreed))))))))))
    (when verbose
      (format t "~&~%  ---- scaffold vs cxml-stp, W3C tree ----~%")
      (format t "  compared ~D, agreed ~D; scaffold refused ~D, cxml refused ~D~%"
              compared agreed scaffold-refused cxml-refused)
      (format t "  elements differing only by element-only whitespace (allowed): ~D~%"
              *element-content-whitespace*)
      (dolist (s (reverse samples)) (format t "    ~A~%" s)))
    (multiple-value-bind (wf-pass wf-fail) (check-well-formedness :verbose verbose)
      (values (+ agreed wf-pass) (+ (- compared agreed) wf-fail)))))
