;;;; pilot/structured-docs/doc-pilot.lisp — comparison pilot for docs/design-structured-documentation.md
;;;;
;;;; Option A: structured XML documentation is the source; docstrings are
;;;;           rendered from it (XSLT, this engine) and synced into the .lisp
;;;;           by form identity.
;;;; Option B: literate XHTML is the source; the whole .lisp is tangled from
;;;;           it (XSLT, this engine).
;;;;
;;;; Both on one fixture, pilot/fixtures/corpus-cache.lisp. The editing API is
;;;; prototyped here as functions; wiring it into ai-interact-mcp and a hook is
;;;; the follow-up for whichever option the evidence favours. PLAY-MODE CODE.

(defpackage #:doc-pilot
  (:use #:cl)
  (:export #:run-all))

(in-package #:doc-pilot)

(defvar *here* (make-pathname :name nil :type nil :defaults #.(or *compile-file-truename* *load-truename*)))
(defparameter *fixture* (merge-pathnames "fixtures/corpus-cache.lisp" *here*))
(defparameter *out* (merge-pathnames "out/" *here*))
(defparameter *file-id* "tools/corpus-cache.lisp"
  "The tracked path the fixture stands for: the file half of every URI.")

(defun slurp (p) (uiop:read-file-string p :external-format :utf-8))
(defun spit (p s)
  (ensure-directories-exist p)
  (with-open-file (o p :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string s o))
  p)
(defun sha (s)
  (string-trim '(#\Newline #\Space)
               (uiop:run-program '("shasum" "-a" "256") :input (make-string-input-stream s)
                                 :output '(:string :stripped t))))

(defun count-matches (needle haystack)
  (loop for i = (search needle haystack) then (search needle haystack :start2 (1+ i))
        while i count t))

(defun transform (xsl source)
  (funcall (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT") xsl source))

;;; ---------------------------------------------------------------------------
;;; The segment scanner: a .lisp file as FORM / COMMENT / RAW segments, each
;;; with its exact text (no final newline) and NL, the newlines that follow.
;;; Concatenating (text + NL newlines) reproduces the file byte for byte.

(defun line-end (text pos) (or (position #\Newline text :start pos) (length text)))
(defun blank-line-p (text pos)
  (let ((e (line-end text pos))) (and (< pos (length text)) (= e pos))))

(defun form-identity (form package)
  "(URI KIND NAME-STRING) for a top-level FORM read in PACKAGE."
  (let* ((head (and (consp form) (symbolp (car form)) (string-downcase (symbol-name (car form)))))
         (name (and (consp form) (cdr form) (second form))))
    (cond
      ((member head '("defun" "defmacro" "defvar" "defparameter" "defgeneric") :test #'equal)
       (values (format nil "~a#~(~a~):~(~a~)" *file-id* (package-name package) (symbol-name name))
               head (string-downcase (symbol-name name))))
      ((member head '("defpackage" "in-package") :test #'equal)
       (values (format nil "~a#~a(~(~a~))" *file-id* head (string name)) head (string-downcase (string name))))
      (t (values (format nil "~a#form-~a" *file-id* (sha (prin1-to-string form))) (or head "form") "")))))

(defun docstring-of (form)
  (let ((head (and (consp form) (symbolp (car form)) (string-downcase (symbol-name (car form))))))
    (cond ((member head '("defun" "defmacro") :test #'equal)
           (let ((body (cdddr form))) (and (stringp (car body)) (cdr body) (car body))))
          ((member head '("defvar" "defparameter") :test #'equal)
           (and (stringp (fourth form)) (fourth form))))))

(defun scan (text)
  "Segments of TEXT. Reads each form in the package the file has put in force."
  (let ((pos 0) (n (length text)) (segs '()) (*package* (find-package "CL-USER")))
    (flet ((add-nl () (when segs (incf (getf (first segs) :nl)))))
      (loop while (< pos n) do
        (cond
          ((blank-line-p text pos) (add-nl) (incf pos))
          ((char= (char text pos) #\;)
           (let ((start pos) (lines '()))
             (loop while (and (< pos n) (char= (char text pos) #\;))
                   do (let ((e (line-end text pos)))
                        (push (subseq text pos e) lines)
                        (setf pos (min n (1+ e)))))
             (push (list :kind :comment :lines (nreverse lines)
                         :text (string-right-trim '(#\Newline) (subseq text start pos)) :nl 1)
                   segs)))
          ((member (char text pos) '(#\Space #\Tab))
           (let ((e (line-end text pos)))
             (push (list :kind :raw :text (subseq text pos e) :nl 1) segs)
             (setf pos (min n (1+ e)))))
          (t
           (multiple-value-bind (form end) (read-from-string text t nil :start pos :preserve-whitespace t)
             (let* ((e (line-end text end))
                    (ftext (subseq text pos e)))
               (multiple-value-bind (uri kind name) (form-identity form *package*)
                 (push (list :kind :form :text ftext :nl 1 :form form :uri uri :head kind :name name
                             :package (package-name *package*) :doc (docstring-of form))
                       segs))
               (when (and (consp form) (eq (car form) 'in-package))
                 (setf *package* (find-package (second form))))
               (setf pos (min n (1+ e)))))))))
    ;; the file's final newline is counted by the last segment's :NL; a file
    ;; without one would over-count, so correct against the text.
    (let ((segs (nreverse segs)))
      (unless (and (plusp n) (char= (char text (1- n)) #\Newline))
        (decf (getf (car (last segs)) :nl)))
      segs)))

(defun assemble (segs)
  (with-output-to-string (o)
    (dolist (s segs)
      (write-string (getf s :text) o)
      (dotimes (i (getf s :nl)) (terpri o)))))

(defun docstring-span (ftext doc)
  "(START END) of DOC's string literal inside form text FTEXT: the first
   literal that reads back as DOC."
  (loop for i = (position #\" ftext) then (position #\" ftext :start (1+ i))
        while i
        do (multiple-value-bind (v end) (ignore-errors (read-from-string ftext t nil :start i :preserve-whitespace t))
             (when (and (stringp v) (string= v doc)) (return (list i end))))))

;;; ---------------------------------------------------------------------------
;;; XML helpers

(defun xml-escape (s)
  (with-output-to-string (o)
    (loop for c across s do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
                              (#\> (write-string "&gt;" o)) (#\" (write-string "&quot;" o))
                              (t (write-char c o))))))
(defun cdata (s)
  "S as CDATA, split wherever it contains ]]>."
  (format nil "<![CDATA[~a]]>"
          (with-output-to-string (o)
            (loop with i = 0 for j = (search "]]>" s :start2 i)
                  do (write-string (subseq s i (or j (length s))) o)
                     (if j (progn (write-string "]]]]><![CDATA[>" o) (setf i (+ j 3))) (return))))))
(defun id-safe (uri)
  (let ((frag (subseq uri (1+ (position #\# uri)))))
    (substitute-if #\. (lambda (c) (not (or (alphanumericp c) (find c "-_.")))) frag)))

;;; ===========================================================================
;;; OPTION A — doc XML is the source; docstrings are rendered and synced

(defun doc-indent (doc)
  "The common indentation of DOC's continuation lines (the convention: the
   first line follows the quote, the rest are indented)."
  (let ((lines (rest (uiop:split-string doc :separator '(#\Newline)))))
    (or (loop for l in lines unless (string= (string-trim " " l) "")
              minimize (or (position #\Space l :test-not #'char=) 0))
        0)))

(defun caps-lead-p (para)
  "A paragraph that opens with an upper-case phrase — \"THE RESOLVER: …\",
   \"WHY A DIGEST …\" — the docstrings' heading convention: the text before
   the first lower-case letter carries at least six upper-case letters."
  (let* ((stop (or (position-if #'lower-case-p para) (length para)))
         (lead (subseq para 0 stop)))
    (>= (count-if #'upper-case-p lead) 6)))

(defun a-extract (segs)
  "Bootstrap: the docstrings of SEGS as the doc XML (the source of truth)."
  (with-output-to-string (o)
    (format o "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<docs xmlns=\"urn:x-cl-xml-vocabularies:doc\" file=\"~a\">~%"
            *file-id*)
    (dolist (s segs)
      (let ((doc (getf s :doc)))
        (when doc
          (let* ((ind (doc-indent doc))
                 (lines (uiop:split-string doc :separator '(#\Newline)))
                 (stripped (cons (first lines)
                                 (mapcar (lambda (l) (if (>= (length l) ind) (subseq l ind) (string-left-trim " " l)))
                                         (rest lines))))
                 (paras (uiop:split-string (format nil "~{~a~^~%~}" stripped) :separator '(#\Page))))
            ;; paragraphs split on blank lines
            (setf paras (let ((acc '()) (cur '()))
                          (dolist (l stripped) (if (string= l "") (progn (push (nreverse cur) acc) (setf cur '()))
                                                   (push l cur)))
                          (push (nreverse cur) acc)
                          (mapcar (lambda (ls) (format nil "~{~a~^~%~}" ls)) (nreverse acc))))
            (format o "  <doc for=\"~a\" kind=\"~a\" indent=\"~d\">~%" (xml-escape (getf s :uri)) (getf s :head) ind)
            (dolist (p paras)
              (format o "    <p~:[~; class=\"lead\"~]>~a</p>~%" (caps-lead-p p) (xml-escape p)))
            (format o "  </doc>~%")))))
    (format o "</docs>~%")))

(defparameter *a-render-xsl*
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'
    xmlns:d='urn:x-cl-xml-vocabularies:doc' xmlns:xs='http://www.w3.org/2001/XMLSchema'>
  <xsl:output method='text'/>
  <!-- Each doc as a Lisp pair (URI . DOCSTRING): paragraphs joined by a blank
       line, every non-first, non-empty line re-indented by @indent, and the
       text escaped for a Lisp string literal. -->
  <xsl:template match='/'>
    <xsl:text>(</xsl:text>
    <xsl:for-each select='//d:doc'>
      <xsl:variable name='ind' select='string-join((1 to xs:integer(@indent)) ! &quot; &quot;)'/>
      <xsl:variable name='joined' select='string-join(d:p ! string(.), codepoints-to-string((10,10)))'/>
      <xsl:variable name='lines' select='tokenize($joined, codepoints-to-string(10))'/>
      <xsl:variable name='text' select='string-join(for $i in 1 to count($lines) return
            (if ($i = 1 or $lines[$i] = &quot;&quot;) then $lines[$i] else concat($ind, $lines[$i])), codepoints-to-string(10))'/>
      <xsl:text>(&quot;</xsl:text><xsl:value-of select='@for'/><xsl:text>&quot; . &quot;</xsl:text>
      <!-- escape \\ and &quot; for a Lisp literal by CODEPOINT, not by regex:
           a regex here is a second escaping layer inside a Lisp string -->
      <xsl:value-of select='string-join(for $c in string-to-codepoints($text) return
            (if ($c = (92, 34)) then codepoints-to-string((92, $c)) else codepoints-to-string($c)), &quot;&quot;)'/>
      <xsl:text>&quot;)</xsl:text>
    </xsl:for-each>
    <xsl:text>)</xsl:text>
  </xsl:template>
</xsl:stylesheet>")

(defun a-render (xml)
  "URI -> docstring, rendered from the doc XML by the engine's XSLT."
  (let ((*read-eval* nil)) (read-from-string (transform *a-render-xsl* xml))))

(defun a-sync (segs rendered)
  "SEGS with every managed docstring replaced by its rendering, by identity."
  (mapcar (lambda (s)
            (let ((r (and (eq (getf s :kind) :form) (cdr (assoc (getf s :uri) rendered :test #'string=)))))
              (if (and r (getf s :doc))
                  (destructuring-bind (a b) (docstring-span (getf s :text) (getf s :doc))
                    (let ((c (copy-list s)))
                      (setf (getf c :text) (concatenate 'string (subseq (getf s :text) 0 a)
                                                        (prin1-to-string r) (subseq (getf s :text) b))
                            (getf c :doc) r)
                      c))
                  s)))
          segs))

(defun a-parity (source-text xml)
  "The gate guard: every documented definition's docstring equals its
   rendering; every doc names a definition; every docstring has a doc.
   Returns a list of findings, NIL when clean."
  (let* ((segs (scan source-text)) (rendered (a-render xml)) (findings '()))
    (dolist (s segs)
      (when (and (eq (getf s :kind) :form) (getf s :doc))
        (let ((r (assoc (getf s :uri) rendered :test #'string=)))
          (cond ((null r) (push (list :undocumented-in-xml (getf s :uri)) findings))
                ((string/= (cdr r) (getf s :doc)) (push (list :stale-docstring (getf s :uri)) findings))))))
    (dolist (r rendered)
      (unless (find (car r) segs :key (lambda (s) (getf s :uri)) :test #'equal)
        (push (list :orphan-doc (car r)) findings)))
    (nreverse findings)))

(defun a-edit-form (source-text uri new-form-text &key doc)
  "THE PROTOTYPE API (option A): replace the definition URI with
   NEW-FORM-TEXT, which must carry NO docstring; DOC names the doc element
   whose rendering is inserted after the third element (the lambda list of
   a defun, the value of a defvar). Refusals are values, not errors."
  (let ((form (let ((*package* (find-package "CORPUS-CACHE"))) (read-from-string new-form-text))))
    (when (docstring-of form)
      (return-from a-edit-form (values nil "refused: docstrings in this file are projections; pass :doc")))
    (unless doc (return-from a-edit-form (values nil "refused: no :doc URI")))
    (let* ((rendered (a-render (slurp (merge-pathnames "A/corpus-cache.xml" *out*))))
           (r (cdr (assoc doc rendered :test #'string=)))
           (segs (scan source-text))
           (target (find uri segs :key (lambda (s) (getf s :uri)) :test #'equal)))
      (cond ((null r) (values nil (format nil "refused: no doc element for ~a" doc)))
            ((null target) (values nil (format nil "refused: no definition ~a" uri)))
            (t (let ((pos 1))
                 (let ((*package* (find-package "CORPUS-CACHE")))
                   (dotimes (i 3)
                     (setf pos (nth-value 1 (read-from-string new-form-text t nil :start pos
                                                                              :preserve-whitespace t)))))
                 (setf (getf target :text)
                       (concatenate 'string (subseq new-form-text 0 pos)
                                    (format nil "~%  ~s" r) (subseq new-form-text pos)))
                 (values (assemble segs) "accepted")))))))

;;; ===========================================================================
;;; OPTION B — literate XHTML is the source; the .lisp is tangled from it

(defun comment-prefix (lines)
  "The common prefix of a comment run — the run of semicolons — when every
   line is PREFIX, or PREFIX + one space + text. NIL when some line breaks
   the rule (then the run is kept verbatim)."
  (let* ((p (subseq (first lines) 0 (or (position #\; (first lines) :test-not #'char=) (length (first lines))))))
    (and (every (lambda (l) (or (string= l p)
                                (and (> (length l) (1+ (length p)))
                                     (string= p (subseq l 0 (length p)))
                                     (char= #\Space (char l (length p)))
                                     (char/= #\Space (char l (1- (length l)))))))
                lines)
         p)))

(defun b-weave (segs)
  "Bootstrap: SEGS as literate XHTML (the source of truth)."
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
" *file-id*)
    (dolist (s segs)
      (ecase (getf s :kind)
        (:comment
         (let ((p (comment-prefix (getf s :lines))))
           (if p
               (let* ((texts (mapcar (lambda (l) (if (string= l p) "" (subseq l (1+ (length p))))) (getf s :lines)))
                      (paras (let ((acc '()) (cur '()))
                               (dolist (l texts) (if (string= l "") (progn (push (nreverse cur) acc) (setf cur '()))
                                                     (push l cur)))
                               (push (nreverse cur) acc)
                               (nreverse acc))))
                 (format o "<div class=\"prose\" data-tangle=\"~a\" data-prefix=\"~a\" data-nl=\"~d\">~%"
                         *file-id* p (getf s :nl))
                 (dolist (pl paras) (format o "<p>~a</p>~%" (xml-escape (format nil "~{~a~^~%~}" pl))))
                 (format o "</div>~%"))
               (format o "<pre class=\"lisp-raw\" data-tangle=\"~a\" data-nl=\"~d\">~a</pre>~%"
                       *file-id* (getf s :nl) (cdata (getf s :text))))))
        (:raw
         (format o "<pre class=\"lisp-raw\" data-tangle=\"~a\" data-nl=\"~d\">~a</pre>~%"
                 *file-id* (getf s :nl) (cdata (getf s :text))))
        (:form
         (format o "<section id=\"~a\">~%<h3>~a ~a</h3>~%<pre><code class=\"language-lisp\" data-tangle=\"~a\" data-for=\"~a\" data-nl=\"~d\">~a</code></pre>~%</section>~%"
                 (id-safe (getf s :uri)) (getf s :head) (xml-escape (getf s :name))
                 *file-id* (xml-escape (getf s :uri)) (getf s :nl) (cdata (getf s :text))))))
    (format o "</body>~%</html>~%")))

(defparameter *b-tangle-xsl*
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'
    xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xs='http://www.w3.org/2001/XMLSchema'>
  <xsl:output method='text'/>
  <!-- THE TANGLE. One record per tangled element, in document order:
       ID, U+E000, the element's text, U+E001 (private-use: legal XML characters, unlike C0 controls). The .lisp is the texts
       concatenated; the IDs are the source map, so a compiler position in the
       .lisp maps back to a section without a marker in the tangled file. -->
  <xsl:template match='/'>
    <xsl:for-each select='//*[@data-tangle]'>
      <xsl:value-of select='(@data-for, ancestor::h:section[1]/@id, concat(local-name(), &quot;-&quot;, position()))[1]'/>
      <xsl:value-of select='codepoints-to-string(57344)'/>
      <xsl:apply-templates select='.' mode='text'/>
      <xsl:value-of select='string-join((1 to xs:integer(@data-nl)) ! codepoints-to-string(10))'/>
      <xsl:value-of select='codepoints-to-string(57345)'/>
    </xsl:for-each>
  </xsl:template>
  <xsl:template match='h:div[@data-prefix]' mode='text'>
    <xsl:variable name='p' select='string(@data-prefix)'/>
    <xsl:value-of select='string-join(
        for $para in h:p return string-join(
          for $l in tokenize(string($para), codepoints-to-string(10))
          return (if ($l = &quot;&quot;) then $p else concat($p, &quot; &quot;, $l)),
          codepoints-to-string(10)),
        concat(codepoints-to-string(10), $p, codepoints-to-string(10)))'/>
  </xsl:template>
  <xsl:template match='*' mode='text'><xsl:value-of select='string(.)'/></xsl:template>
</xsl:stylesheet>")

(defun b-records (xhtml)
  "((ID . TEXT) ...) — the tangle, with its source map."
  (let ((out (transform *b-tangle-xsl* xhtml)))
    (loop for rec in (uiop:split-string out :separator (string (code-char #xE001)))
          for us = (position (code-char #xE000) rec)
          when us collect (cons (subseq rec 0 us) (subseq rec (1+ us))))))

(defun b-tangle (xhtml) (apply #'concatenate 'string (mapcar #'cdr (b-records xhtml))))

(defun b-line->block (xhtml line)
  "Which block holds 1-based LINE of the tangled file."
  (let ((at 1))
    (dolist (r (b-records xhtml))
      (let ((n (count #\Newline (cdr r))))
        (when (< line (+ at (max n 1))) (return (car r)))
        (incf at n)))))

(defun b-parity (xhtml lisp-text)
  "The gate guard: tangle(xhtml) = the .lisp, else the first differing block."
  (let ((recs (b-records xhtml)) (at 0))
    (dolist (r recs (if (= at (length lisp-text)) nil (list :trailing-text-in-lisp)))
      (let ((len (length (cdr r))))
        (unless (and (<= (+ at len) (length lisp-text))
                     (string= (cdr r) lisp-text :start2 at :end2 (+ at len)))
          (return (list :projection-edited-at (car r))))
        (incf at len)))))

(defun b-edit-block (xhtml uri new-code)
  "THE PROTOTYPE API (option B): replace the code of the block whose
   data-for is URI. NEW-CODE must read as ONE form whose identity is URI —
   a rename is its own operation, never a side effect of an edit."
  (let* ((forms (ignore-errors (let ((*package* (find-package "CORPUS-CACHE")))
                                 (with-input-from-string (s new-code)
                                   (loop for f = (read s nil s) until (eq f s) collect f))))))
    (unless (= 1 (length forms))
      (return-from b-edit-block (values nil (format nil "refused: expected one form, read ~d" (length forms)))))
    (let ((id (form-identity (first forms) (find-package "CORPUS-CACHE"))))
      (unless (string= id uri)
        (return-from b-edit-block (values nil (format nil "refused: the form is ~a, not ~a (a rename is its own operation)" id uri)))))
    (let* ((key (format nil "data-for=\"~a\"" (xml-escape uri)))
           (at (search key xhtml)))
      (unless at (return-from b-edit-block (values nil (format nil "refused: no block ~a" uri))))
      (let* ((c0 (+ (search "<![CDATA[" xhtml :start2 at) 9))
             (c1 (search "]]></code>" xhtml :start2 c0)))
        (values (concatenate 'string (subseq xhtml 0 c0) new-code (subseq xhtml c1)) "accepted")))))

;;; ===========================================================================
;;; The verification cache: content-addressed, every input in the key

(defparameter *cache-dir* (merge-pathnames "cache/" *out*))
(defun cache-key (&rest inputs) (sha (format nil "~{~a~^~c~}" (loop for i in inputs collect (sha i) collect (code-char 0)))))
(defun cached-verify (thunk &rest inputs)
  "Run THUNK (a parity check returning findings) unless INPUTS were already
   verified clean. Returns (values FINDINGS RAN-P)."
  (let ((mark (merge-pathnames (apply #'cache-key inputs) *cache-dir*)))
    (if (probe-file mark)
        (values nil nil)
        (let ((f (funcall thunk)))
          (unless f (spit mark "verified"))
          (values f t)))))
