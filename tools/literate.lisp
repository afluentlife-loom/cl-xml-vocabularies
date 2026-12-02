;;;; tools/literate.lisp — literate XHTML as the source of a .lisp file.
;;;;
;;;; A MANAGED file is a .lisp with a sibling .xhtml of the same name
;;;; (tools/foo.lisp + tools/foo.xhtml). The XHTML is the source of truth —
;;;; prose, with each top-level form in a <pre><code> block — and the .lisp
;;;; is TANGLED from it by tools/literate/tangle.xsl, run by this engine.
;;;; Decided 2026-09-30 (docs/design-structured-documentation.md, Option B)
;;;; on a comparison pilot (pilot/structured-docs/).
;;;;
;;;; ONE BLOCK IS ONE TOP-LEVEL FORM, addressed by identity — FILE#POINTER,
;;;; the pointer a revision URI's (docs/design-revision-uris.md):
;;;; `tools/x.lisp#function(p::f)', `#variable(p::*v*)', `#form(3)' — never
;;;; by line. That is
;;;; what makes ABSORB safe where org-mode's detangle is fragile: an edit
;;;; made to the .lisp by the structure editors (which also work by form
;;;; identity) maps back onto exactly one block.
;;;;
;;;;   WEAVE   .lisp → .xhtml     bootstrap a file into management
;;;;   TANGLE  .xhtml → .lisp     the projection; byte-identical to the source
;;;;   PARITY  tangle ≡ .lisp     the gate's check (literate-parity)
;;;;   ABSORB  an edited .lisp → its .xhtml, verified, or refused and restored
;;;;
;;;; ai-interact-mcp's structure editors call ABSORB through
;;;; AI-INTERACT-MCP:*MANAGED-FILE-HOOK*, registered when this file loads.

(defpackage #:literate
  (:use #:cl)
  (:export #:managed-p #:weave #:canonicalize #:tangle #:tangle-records #:parity #:absorb
           #:line-block #:check #:managed-files #:validate-source #:migrate-identities #:repin))

(in-package #:literate)

(defun slurp (p) (uiop:read-file-string p :external-format :utf-8))
(defun spit (p s)
  (with-open-file (o p :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string s o))
  p)

(defun managed-p (lisp-path)
  "The sibling .xhtml of LISP-PATH when it is managed, else NIL."
  (probe-file (make-pathname :type "xhtml" :defaults lisp-path)))

;;; ---------------------------------------------------------------------------
;;; Segments: a .lisp as FORM / COMMENT / RAW, each with its exact text (no
;;; final newline) and NL, the newlines after it. Concatenating (text + NL
;;; newlines) reproduces the file byte for byte.

(defun %line-end (text pos) (or (position #\Newline text :start pos) (length text)))

(defun scan (text)
  "The segments of TEXT: ;-comment runs, raw lines, and top-level forms.

   NOTHING IS READ (since 2026-10-01). A form's extent, its identity and its
   heading come from rev-uri's LEXICAL scanner — so a file is scanned the
   same in any image, whether or not its packages (or a package it names in
   a qualified symbol, other:g) exist there, and a #. never evaluates.
   IDENTITIES are revision-URI pointers (docs/design-revision-uris.md):
   function(p::f), variable(p::*v*), method(…), type(…), package(p),
   form(in-package p), form(n)."
  (let ((pos 0) (n (length text)) (segs '()))
    (flet ((add-nl () (when segs (incf (getf (first segs) :nl)))))
      (loop while (< pos n) do
        (let ((e (%line-end text pos)))
          (cond
            ((= e pos) (add-nl) (incf pos))
            ((char= (char text pos) #\;)
             (let ((start pos) (lines '()))
               (loop while (and (< pos n) (char= (char text pos) #\;))
                     do (let ((e (%line-end text pos)))
                          (push (subseq text pos e) lines)
                          (setf pos (min n (1+ e)))))
               (push (list :kind :comment :lines (nreverse lines)
                           :text (string-right-trim '(#\Newline) (subseq text start pos)) :nl 1)
                     segs)))
            ((member (char text pos) '(#\Space #\Tab))
             (push (list :kind :raw :text (subseq text pos e) :nl 1) segs)
             (setf pos (min n (1+ e))))
            (t
             (let ((fe (%line-end text (nth-value 1 (rev-uri::read-item text pos)))))
               ;; :ID :HEAD :NAME present now, so the SETF GETFs below change
               ;; this plist in place (on an absent key they would only
               ;; rebind the loop variable — measured: every identity NIL)
               (push (list :kind :form :start pos :text (subseq text pos fe) :nl 1
                           :id nil :head nil :name nil)
                     segs)
               (setf pos (min n (1+ fe)))))))))
    (let ((segs (nreverse segs)))
      (when (and segs (not (and (plusp n) (char= (char text (1- n)) #\Newline))))
        (decf (getf (car (last segs)) :nl)))
      (let ((records (rev-uri:scan-forms text))
            (pointers (rev-uri:form-pointers text))
            (forms (remove :form segs :key (lambda (s) (getf s :kind)) :test-not #'eq)))
        (unless (and (= (length records) (length forms))
                     (every (lambda (s r) (= (getf s :start) (getf r :start))) forms records))
          (error "literate: the line scan and the form scan disagree on where forms begin (~d vs ~d forms)"
                 (length forms) (length records)))
        (loop for s in forms for r in records for p in pointers
              do (let ((name (getf r :name)))
                   (setf (getf s :id) p
                         (getf s :head) (or (getf r :head) "form")
                         (getf s :name) (cond ((null name) "")
                                              ((search "::" name) (subseq name (+ 2 (search "::" name))))
                                              (t name))))))
      segs)))

;;; ---------------------------------------------------------------------------
;;; XHTML writing

(defun %xml (s)
  (with-output-to-string (o)
    (loop for c across s do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
                              (#\> (write-string "&gt;" o)) (#\" (write-string "&quot;" o))
                              (t (write-char c o))))))

(defun %cdata (s)
  (with-output-to-string (o)
    (write-string "<![CDATA[" o)
    (loop with i = 0 for j = (search "]]>" s :start2 i)
          do (write-string (subseq s i (or j (length s))) o)
             (if j (progn (write-string "]]]]><![CDATA[>" o) (setf i (+ j 3))) (return)))
    (write-string "]]>" o)))

(defun %typed-id (pointer)
  "POINTER's typed id — its xml:id, by rev-uri:encode-pointer (the ONE
   encoder; typed-id.sch checks it in XPath) — or NIL for an ORDINAL,
   form(n), which names a position rather than a definition. Replaces the
   section id (2026-10-03), which made each character outside [letters
   digits _ . -] a \".\" and so collided for distinct definitions."
  (unless (and (> (length pointer) 6)
               (string= "form(" pointer :end2 5)
               (char= #\) (char pointer (1- (length pointer))))
               (every #'digit-char-p (subseq pointer 5 (1- (length pointer)))))
    (rev-uri:encode-pointer pointer)))

(defun %comment-prefix (lines)
  "The semicolon prefix of a comment run whose every line is PREFIX or
   PREFIX + one space + text without trailing space; else NIL (kept raw)."
  (let ((p (subseq (first lines) 0 (or (position #\; (first lines) :test-not #'char=)
                                      (length (first lines))))))
    (and (every (lambda (l) (or (string= l p)
                                (and (> (length l) (1+ (length p)))
                                     (string= p (subseq l 0 (length p)))
                                     (char= #\Space (char l (length p)))
                                     (char/= #\Space (char l (1- (length l)))))))
                lines)
         p)))

(defun %section (file seg)
  (let ((typed (%typed-id (getf seg :id))))
    (format nil "<section>~%<h3>~a ~a</h3>~%<pre><code class=\"language-lisp\" data-tangle=\"~a\" data-for=\"~a#~a\"~@[ xml:id=\"~a\"~]~@[ id=\"~a\"~] data-nl=\"~d\">~a</code></pre>~%</section>~%"
            (getf seg :head) (%xml (getf seg :name))
            file file (%xml (getf seg :id)) typed typed (getf seg :nl) (%cdata (getf seg :text)))))

(defun %weave-string (file segs)
  (with-output-to-string (o)
    (format o "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<html xmlns=\"http://www.w3.org/1999/xhtml\">
<head><meta charset=\"utf-8\"/><title>~a</title>
<style>
 body { max-width: 52rem; margin: 2rem auto; padding: 0 1rem; font: 16px/1.5 Georgia, serif; color: #222; background: #fdfdfb; }
 .prose p { white-space: pre-wrap; margin: .6rem 0; }
 section { border-top: 1px solid #ddd; margin-top: 1.4rem; }
 section h3 { font: 600 14px/1.3 ui-monospace, Menlo, monospace; color: #555; margin: .8rem 0 .3rem; }
 pre { background: #f4f3ee; padding: .8rem; overflow-x: auto; font: 13px/1.45 ui-monospace, Menlo, monospace; }
 pre.lisp-raw { opacity: .6; }
 @media (prefers-color-scheme: dark) { body { background: #1b1b1a; color: #ddd; } pre { background: #262624; } section { border-color: #333; } }
</style></head>
<body>
" file)
    (dolist (s segs)
      (ecase (getf s :kind)
        (:comment
         (let ((p (%comment-prefix (getf s :lines))))
           (if p
               (let* ((texts (mapcar (lambda (l) (if (string= l p) "" (subseq l (1+ (length p)))))
                                     (getf s :lines)))
                      (paras (let ((acc '()) (cur '()))
                               (dolist (l texts)
                                 (if (string= l "") (progn (push (nreverse cur) acc) (setf cur '()))
                                     (push l cur)))
                               (nreverse (cons (nreverse cur) acc)))))
                 (format o "<div class=\"prose\" data-tangle=\"~a\" data-prefix=\"~a\" data-nl=\"~d\">~%"
                         file p (getf s :nl))
                 (dolist (pl paras) (format o "<p>~a</p>~%" (%xml (format nil "~{~a~^~%~}" pl))))
                 (format o "</div>~%"))
               (format o "<pre class=\"lisp-raw\" data-tangle=\"~a\" data-nl=\"~d\">~a</pre>~%"
                       file (getf s :nl) (%cdata (getf s :text))))))
        (:raw
         (format o "<pre class=\"lisp-raw\" data-tangle=\"~a\" data-nl=\"~d\">~a</pre>~%"
                 file (getf s :nl) (%cdata (getf s :text))))
        (:form (write-string (%section file s) o))))
    (format o "</body>~%</html>~%")))

(defun %file-id (lisp-path)
  "LISP-PATH relative to its project root — the file half of every
   identity. The root is the nearest ancestor holding
   cl-xml-vocabularies.asd, found from the FILE, not from ASDF: the image
   editing a file (the MCP server's) may resolve the system to another
   checkout than the one the file is in — a worktree, say."
  (let* ((p (truename lisp-path))
         (root (loop for d = (make-pathname :name nil :type nil :defaults p)
                       then (merge-pathnames "../" d)
                     repeat 12
                     when (probe-file (merge-pathnames "cl-xml-vocabularies.asd" d))
                       return (namestring (truename d)))))
    (if (and root (eql 0 (search root (namestring p))))
        (subseq (namestring p) (length root))
        (namestring p))))

;;; ---------------------------------------------------------------------------
;;; Tangle

(defvar *here*
  (make-pathname :name nil :type nil :defaults #.(or *compile-file-truename* *load-truename*))
  "This SOURCE file's directory, captured at read time (under ASDF the file
   loads as a FASL from ~/.cache). The stylesheet is found beside it, never
   through ASDF, for the reason %FILE-ID gives.")

(defun %stylesheet ()
  (slurp (merge-pathnames "literate/tangle.xsl" *here*)))

(defun tangle-records (xhtml-text)
  "((ID . TEXT) ...) — the tangle of XHTML-TEXT with its source map."
  (let ((out (funcall (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT")
                      (%stylesheet) xhtml-text)))
    (loop for rec in (uiop:split-string out :separator (string (code-char #xE001)))
          for us = (position (code-char #xE000) rec)
          when us collect (cons (subseq rec 0 us) (subseq rec (1+ us))))))

(defun tangle (xhtml-text)
  (apply #'concatenate 'string (mapcar #'cdr (tangle-records xhtml-text))))

(defun line-block (xhtml-text line)
  "The block holding 1-based LINE of the tangled file: the way back from a
   compiler position (a reader error) to the source, with no marker in the
   .lisp. A semantic error needs none — the compiler names the definition,
   which IS the block's identity."
  (let ((at 1))
    (dolist (r (tangle-records xhtml-text))
      (let ((k (count #\Newline (cdr r))))
        (when (< line (+ at (max k 1))) (return (car r)))
        (incf at k)))))

(defun weave (lisp-path)
  "Bring LISP-PATH under management: write its sibling .xhtml, verified to
   tangle back byte-identically. Refuses when the .xhtml exists."
  (let ((x (make-pathname :type "xhtml" :defaults lisp-path))
        (text (slurp lisp-path)))
    (when (probe-file x) (error "literate: ~a already exists — the source is managed" x))
    (let ((xhtml (canonicalize (%weave-string (%file-id lisp-path) (scan text)))))
      (unless (string= (tangle xhtml) text)
        (error "literate: weaving ~a does not tangle back byte-identically — refusing" lisp-path))
      (let ((problems (validate-source xhtml)))
        (when problems
          (error "literate: weaving ~a gives an invalid source — refusing:~{~%  ~a~}" lisp-path problems)))
      (spit x xhtml))))

(defun parity (lisp-path)
  "NIL when LISP-PATH is the tangle of its .xhtml, else (:EDITED-AT ID) for
   the first block whose text the .lisp does not carry."
  (let* ((xhtml (slurp (managed-p lisp-path))) (text (slurp lisp-path)) (at 0))
    (dolist (r (tangle-records xhtml) (if (= at (length text)) nil (list :trailing-text)))
      (let ((k (length (cdr r))))
        (unless (and (<= (+ at k) (length text)) (string= (cdr r) text :start2 at :end2 (+ at k)))
          (return (list :edited-at (car r))))
        (incf at k)))))

(defvar *schemas* nil
  "(STAMP GRAMMAR RULES): the format's two schemas compiled, with the
   write dates they were compiled at — recompiled when either file changes,
   so an edited schema is never judged by its stale compilation.")

(defun %schemas ()
  "(GRAMMAR RULES TYPED-RULES), compiled from literate/literate.rnc and .sch
   beside this file and typed-id/typed-id.sch beside them. literate.rnc
   INCLUDES typed-id.rnc (a block's xml:id is its typed identity), so the
   grammar is compiled with a resolver that reads an include relative to the
   including file; every file it reaches is in the stamp."
  (let* ((rnc (merge-pathnames "literate/literate.rnc" *here*))
         (sch (merge-pathnames "literate/literate.sch" *here*))
         (typed-rnc (merge-pathnames "typed-id/typed-id.rnc" *here*))
         (typed-sch (merge-pathnames "typed-id/typed-id.sch" *here*))
         (stamp (mapcar #'file-write-date (list rnc sch typed-rnc typed-sch))))
    (unless (equal stamp (first *schemas*))
      (setf *schemas*
            (list stamp
                  (let ((cl-xml-vocabularies/relaxng::*resolver*
                          (cl-xml-vocabularies/relaxng::compact-resolver
                           (lambda (href base)
                             (let ((abs (merge-pathnames href base)))
                               (values (slurp abs) (namestring abs)))))))
                    (cl-xml-vocabularies/relaxng::compile-compact (slurp rnc) :base (namestring rnc)))
                  (cl-xml-vocabularies/schematron:compile-schematron sch)
                  (cl-xml-vocabularies/schematron:compile-schematron typed-sch))))
    (rest *schemas*)))

(defun validate-source (xhtml-text)
  "NIL when XHTML-TEXT is a valid literate source, else a list of problems:
   the format's grammar (literate/literate.rnc, RELAX NG, which includes
   typed-id/typed-id.rnc) and its rules (literate/literate.sch and
   typed-id/typed-id.sch, Schematron), all found beside this file and run by
   this engine. Each rule problem is \"ID: message\". WEAVE and ABSORB refuse
   to write an invalid source; the PostToolUse hook
   tools/literate-validate-hook.sh reports one written by any other path."
  (destructuring-bind (grammar &rest rule-sets) (%schemas)
    (let* ((doc (cl-xml-vocabularies/dom:parse-xml (coerce xhtml-text '(simple-array character (*)))))
           (root (find :element (cl-xml-vocabularies/dom:child-nodes doc) :key #'cl-xml-vocabularies/dom:node-type))
           (fails (loop for rules in rule-sets
                        for svrl = (cl-xml-vocabularies/schematron:validate rules doc)
                        for v = (cl-xml-vocabularies/eval:evaluate-xpath
                                 "//Q{http://purl.oclc.org/dsdl/svrl}failed-assert ! (string(@id) || ': ' || normalize-space(.))"
                                 :environment (cl-xml-vocabularies/eval:make-environment :context-item svrl))
                        append (if (listp v) v (list v)))))
      (append (unless (cl-xml-vocabularies/relaxng:validate grammar root)
                (list "grammar: literate.rnc refuses the document"))
              fails))))

;;; ---------------------------------------------------------------------------
;;; Absorb: an edit made to the .lisp by form, carried into the .xhtml

;;; The XHTML is never edited as text: questions about it are XPath
;;; (literate/query.xsl), changes to it are XSLT (literate/absorb.xsl).
;;; Replaced 2026-09-30 a first cut that located blocks and detected prose by
;;; string search over the markup — whose prose test matched "<p" against
;;; every <pre>, and so refused every deletion and rename as if each would
;;; discard prose. `<p' is a prefix of `<pre>' only as TEXT.

(defun %xsl (name source &rest params)
  "Run tools/literate/NAME over SOURCE (a string) with PARAMS, a plist of
   parameter-name strings and string values; return the serialized result."
  (let* ((parse (find-symbol "PARSE-XML" "CL-XML-VOCABULARIES/DOM"))
         (ss (funcall parse (coerce (slurp (merge-pathnames (concatenate 'string "literate/" name) *here*))
                                    '(simple-array character (*)))))
         (src (funcall parse (coerce source '(simple-array character (*))))))
    (funcall (find-symbol "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT") ss src
             :parameters (loop for (k v) on params by #'cddr collect (cons k v)))))

(defun canonicalize (xhtml-text)
  "XHTML-TEXT in the serializer's canonical form: absorb.xsl with no edits."
  (%xsl "absorb.xsl" xhtml-text))

(defun migrate-identities (lisp-path)
  "Re-address LISP-PATH's managed .xhtml with the identities SCAN gives today
   (literate/migrate-ids.xsl), keeping every other byte of authored content.
   Refuses — writing nothing — unless the result tangles back to the .lisp
   byte for byte and is valid against both schemas. Returns the number of
   blocks re-addressed."
  (let* ((xpath (or (managed-p lisp-path) (error "literate: ~a is not managed" lisp-path)))
         (xhtml (slurp xpath))
         (text (slurp lisp-path))
         (ids (loop for s in (scan text) when (eq (getf s :kind) :form) collect (getf s :id)))
         ;; each identity's typed id beside it, \"\" for an ordinal: the
         ;; stylesheet writes them, never encodes (one encoder, %TYPED-ID)
         (result (%xsl "migrate-ids.xsl" xhtml "ids" (format nil "~{~a~^~%~}" ids)
                       "xml-ids" (format nil "~{~a~^~%~}" (mapcar (lambda (i) (or (%typed-id i) "")) ids)))))
    (unless (string= (tangle xhtml) text)
      (error "literate: ~a is not the tangle of ~a — resync before migrating" lisp-path xpath))
    (unless (string= (tangle result) text)
      (error "literate: migrating ~a would change its tangle — refusing" xpath))
    (let ((problems (validate-source result)))
      (when problems
        (error "literate: migrating ~a gives an invalid source — refusing:~{~%  ~a~}" xpath problems)))
    (spit xpath result)
    (length ids)))

(defun %count-xpath (xhtml-text expr)
  "The value of the XPath EXPR over XHTML-TEXT, EXPR's `h:' and `xi:'
   written as the XHTML and XInclude namespaces (expanded to Q{…} names:
   XPath has no namespace prolog)."
  (let ((doc (cl-xml-vocabularies/dom:parse-xml (coerce xhtml-text '(simple-array character (*)))))
        (q (reduce (lambda (s pair)
                     (uiop:frob-substrings s (list (car pair)) (cdr pair)))
                   '(("h:" . "Q{http://www.w3.org/1999/xhtml}")
                     ("xi:" . "Q{http://www.w3.org/2001/XInclude}"))
                   :initial-value expr)))
    (cl-xml-vocabularies/eval:evaluate-xpath
     q :environment (cl-xml-vocabularies/eval:make-environment :context-item doc))))

(defun repin (lisp-path commit)
  "After COMMIT, PIN the inline code blocks of LISP-PATH's managed .xhtml to
   it (literate/repin.xsl): each becomes an XInclude of its definition at
   COMMIT — only where COMMIT holds exactly the block's text; any other
   stays inline and is counted as refused. COMMIT may be abbreviated; the
   pin carries the full SHA (rev-uri:canonical-commit).

   Refuses — writing nothing — unless the .lisp is the tangle of the .xhtml
   before, and the result tangles to the same bytes and is valid against
   both schemas. Returns (values PINNED REFUSED ALREADY): blocks pinned by
   this call, inline blocks the commit does not hold, blocks pinned before.

   The direction (David, 2026-10-01): a block at rest is a pointer; an
   edited block is inline (ABSORB writes it so); a commit re-pins it."
  (let* ((xpath (or (managed-p lisp-path) (error "literate: ~a is not managed" lisp-path)))
         (xhtml (slurp xpath))
         (text (slurp lisp-path))
         (sha (uiop:symbol-call :rev-uri :canonical-commit "cl-xml-vocabularies" commit)))
    (unless (string= (tangle xhtml) text)
      (error "literate: ~a is not the tangle of ~a — resync before pinning" lisp-path xpath))
    (let* ((already (%count-xpath xhtml "count(//h:code[xi:include])"))
           (result (canonicalize (%xsl "repin.xsl" xhtml "commit" sha)))
           (pinned (- (%count-xpath result "count(//h:code[xi:include])") already))
           (refused (%count-xpath result "count(//h:code[@data-for][not(xi:include)])")))
      (unless (string= (tangle result) text)
        (error "literate: pinning ~a to ~a would change its tangle — refusing" xpath (subseq sha 0 12)))
      (let ((problems (validate-source result)))
        (when problems
          (error "literate: pinning ~a gives an invalid source — refusing:~{~%  ~a~}" xpath problems)))
      (spit xpath result)
      (values pinned refused already))))

(defun %prose-p (xhtml uri)
  (string= "true" (string-trim '(#\Space #\Newline) (%xsl "query.xsl" xhtml "q" "prose" "for" uri))))

(defun %edits-document (file changed gone born fn)
  "The $edits document absorb.xsl reads: data, CDATA-escaped, never spliced
   into a stylesheet."
  (flet ((uri (id) (%xml (format nil "~a#~a" file id))))
    (with-output-to-string (o)
      (write-string "<edits>" o)
      (dolist (s changed)
        (format o "<replace for=\"~a\" nl=\"~d\">~a</replace>" (uri (getf s :id)) (getf s :nl) (%cdata (getf s :text))))
      (dolist (g gone) (format o "<delete for=\"~a\"/>" (uri g)))
      (dolist (b born)
        (let* ((seg (find b fn :key (lambda (x) (getf x :id)) :test #'string=))
               (prev (loop for s in fn until (eq s seg)
                           unless (member (getf s :id) born :test #'string=) collect (getf s :id))))
          (format o "<insert after=\"~a\" for=\"~a\" xml-id=\"~a\" head=\"~a\" name=\"~a\" nl=\"~d\">~a</insert>"
                  (if prev (uri (car (last prev))) "") (uri b) (or (%typed-id b) "")
                  (%xml (getf seg :head)) (%xml (getf seg :name)) (getf seg :nl) (%cdata (getf seg :text)))))
      (write-string "</edits>" o))))

(defun absorb (lisp-path old-text)
  "Carry the edit that turned OLD-TEXT into LISP-PATH's current text into its
   .xhtml. Signals — writing nothing — unless the edit changed, inserted or
   deleted top-level FORMS only, and the re-tangle equals the edited file.
   The caller (the structure editor) restores OLD-TEXT on a signal.

   WHAT changed is read from the Lisp (scanned as Lisp); WHERE it goes in
   the XHTML is by identity, through XSLT — the markup is never searched."
  (let* ((xpath (or (managed-p lisp-path) (error "literate: ~a is not managed" lisp-path)))
         (xhtml (slurp xpath))
         (new-text (slurp lisp-path))
         (file (%file-id lisp-path)))
    (unless (string= (tangle xhtml) old-text)
      (error "literate: ~a was not the tangle of ~a before this edit — resync first" lisp-path xpath))
    (let* ((old (scan old-text)) (new (scan new-text))
           (formp (lambda (s) (eq (getf s :kind) :form)))
           (fo (remove-if-not formp old)) (fn (remove-if-not formp new))
           (ids-old (mapcar (lambda (s) (getf s :id)) fo))
           (ids-new (mapcar (lambda (s) (getf s :id)) fn)))
      (unless (equal (mapcar (lambda (s) (getf s :text)) (remove-if formp old))
                     (mapcar (lambda (s) (getf s :text)) (remove-if formp new)))
        (error "literate: this edit changes comment text outside any form — comments are the prose of ~a; edit them there" xpath))
      (unless (equal (remove-if-not (lambda (i) (member i ids-new :test #'string=)) ids-old)
                     (remove-if-not (lambda (i) (member i ids-old :test #'string=)) ids-new))
        (error "literate: this edit reorders definitions — move sections in ~a instead" xpath))
      (let* ((gone (set-difference ids-old ids-new :test #'string=))
             (born (set-difference ids-new ids-old :test #'string=))
             (changed (remove-if-not
                       (lambda (s) (let ((o (find (getf s :id) fo :key (lambda (x) (getf x :id)) :test #'string=)))
                                     (and o (or (string/= (getf o :text) (getf s :text)) (/= (getf o :nl) (getf s :nl))))))
                       fn)))
        (dolist (g gone)
          (when (%prose-p xhtml (format nil "~a#~a" file g))
            (error "literate: ~a#~a has authored prose in ~a — ~:[deleting~;renaming~] it through a form edit would discard that prose; do it in the XHTML"
                   file g xpath born)))
        (let ((result (%xsl "absorb.xsl" xhtml "edits" (%edits-document file changed gone born fn))))
          (unless (string= (tangle result) new-text)
            (error "literate: absorbing into ~a does not tangle back to the edited file — refusing" xpath))
          ;; a result that tangles right can still break the format's own
          ;; rules (a duplicated identity, an id not derived from it): the
          ;; two schemas judge it before anything is written
          (let ((problems (validate-source result)))
            (when problems
              (error "literate: absorbing into ~a would leave it invalid — refusing:~{~%  ~a~}" xpath problems)))
          (spit xpath result)
          (list :changed (count-if (lambda (s) (let ((o (find (getf s :id) fo :key (lambda (x) (getf x :id)) :test #'string=)))
                                                 (and o (string/= (getf o :text) (getf s :text)))))
                                   changed)
                :inserted born :deleted gone))))))

;;; ---------------------------------------------------------------------------
;;; The gate suite: every managed file is the tangle of its XHTML

(defun managed-files ()
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (loop for dir in '("src/" "tools/" "test/")
          append (remove-if-not #'managed-p
                                (directory (merge-pathnames (concatenate 'string dir "**/*.lisp") root))))))

(defun check (&key verbose)
  "(values PASS FAIL) over the managed files. A suite whose subject is empty
   says so rather than reading as a clean pass."
  (let ((pass 0) (fail 0) (files (managed-files)))
    (dolist (f files)
      (let ((p (handler-case (parity f) (error (e) (list :error (princ-to-string e))))))
        (if p
            (progn (incf fail)
                   (format t "~&  FAIL literate-parity ~a — ~s: the .lisp is not the tangle of its .xhtml.~
                              ~%       Edit the .xhtml (or the form through lisp-edit-form / lisp-patch-form), never the .lisp.~%"
                           (%file-id f) p))
            (progn (incf pass)
                   (when verbose (format t "~&  pass literate-parity ~a~%" (%file-id f)))))))
    (when (null files) (format t "~&  literate-parity: no managed files (a .lisp with a sibling .xhtml)~%"))
    (values pass fail)))

;;; ---------------------------------------------------------------------------
;;; Register with ai-interact-mcp's structure editors when they are present.

(let ((s (and (find-package "AI-INTERACT-MCP") (find-symbol "*MANAGED-FILE-HOOK*" "AI-INTERACT-MCP"))))
  (when s (setf (symbol-value s) 'absorb)))
