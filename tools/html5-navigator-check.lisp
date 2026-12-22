;;;; tools/html5-navigator-check.lisp — the dom-html5 backend as a gate suite.
;;;;
;;;; WHAT THIS GATES. src/dom/html5-navigator.lisp lets XPath and XSLT
;;;; address cl-html5-parser's DOM directly. Its oracle is the route the
;;;; project already trusts: tools/spec-convert.lisp serialises the same
;;;; DOM to XML and the scaffold parses it back, and every tracked
;;;; HTML-shaped spec source is that output. So for each retrieved
;;;; document the two routes must AGREE — on a structural signature
;;;; (element, attribute, text and comment counts, the document's
;;;; string value, a sample of ids) and on the byte-for-byte result of
;;;; the semantic transform — with no second implementation in the
;;;; loop. Measured 2026-09-02 when the backend was written: 10 of 10
;;;; agree, after one defect the differential FOUND (a default
;;;; namespace declaration in foreign content answered as a prefix
;;;; named "xmlns").
;;;;
;;;; WHY FIXTURES TOO. The differential detects disagreement between two
;;;; readers of one DOM; it cannot say what the DOM should be. The
;;;; fixtures below pin the HTML facts the backend exists for — implicit
;;;; end tags, tbody synthesis, entity resolution, case folding, the
;;;; XML/xlink attribute namespaces, doctype exclusion, attribute
;;;; identity, document order — with expectations written from the
;;;; HTML and XDM specifications, not from a run. And one thing the
;;;; converter route must NOT take (internal record of 2026-11-27): an XHTML page, an XML
;;;; declaration and an XHTML DOCTYPE, is refused by name, since the HTML5
;;;; DOM of HTML Tidy's self-closing anchors is not the document.
;;;;
;;;; OFFLINE. The retrieved sources live in specs/retrieved/, gitignored
;;;; (re-fetchable by spec-convert:fetch). A checkout without them runs
;;;; the fixtures and reports the differential as SKIPPED, per document,
;;;; rather than failing on an absent cache.

;; SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01): a differential cell
;; whose semantic stylesheet under specs/ is absent skips by its name
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

(defpackage #:html5-navigator-check
  (:use #:cl)
  (:export #:check #:*fixtures*))

(in-package #:html5-navigator-check)

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defparameter +xhtml-namespace+ "http://www.w3.org/1999/xhtml")

(defun xq (doc expr)
  "EXPR over the HTML document DOC with the XHTML namespace as the
   DEFAULT element namespace — the HTML Standard's own rule for XPath over
   an HTML document (an unprefixed name test matches an element in the
   HTML namespace), declared at this boundary. Until 2026-09-28 the
   fixtures' `//p' matched through bare XPath's any-namespace leniency;
   foreign content (svg) is reached by an explicit local-name(), as the
   fixtures already do."
  (progv (list (sym "*DEFAULT-ELEMENT-NAMESPACE*" "CL-XML-VOCABULARIES/DOM"))
      (list +xhtml-namespace+)
    (funcall (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL") expr
             :environment (funcall (sym "ENV-WITH-CONTEXT-ITEM" "CL-XML-VOCABULARIES/EVAL")
                                   (funcall (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL"))
                                   doc))))

(defun parse-html (source &rest args)
  (apply (sym "PARSE-HTML" "CL-XML-VOCABULARIES/DOM") source args))

(defun scaffold-parse (input)
  (funcall (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM") input))

(defun normalise (v)
  "An XPath result as something EQUAL can compare: booleans and numbers
   as themselves, strings as strings, sequences as lists. A TYPED atomic
   value compares by what it wraps: fn:namespace-uri answers a tagged
   xs:anyURI (F&O 3.1, since 2026-09-25), and its lexical form is the
   string the fixtures record."
  (cond ((eq v :true) t) ((eq v :false) nil)
        ((funcall (sym "TYPED-VALUE-P" "CL-XML-VOCABULARIES/TYPES") v)
         (normalise (funcall (sym "UNWRAP" "CL-XML-VOCABULARIES/TYPES") v)))
        ((and (listp v) (not (null v))) (mapcar #'normalise v))
        ((typep v 'string) v)
        ((integerp v) v)
        (t (let ((s (princ-to-string v))) s))))

;;; ---------------------------------------------------------------
;;; fixtures — (html expression expected)

(defparameter *fixtures*
  `(;; implicit end tags: two p, two li, nothing nested
    ("<p>one<p>two<ul><li>a<li>b</ul>" "count(//p), count(//li), count(//p//p), string((//p)[2])"
     (2 2 0 "two"))
    ;; tbody synthesised; cells closed by the next cell
    ("<table><tr><td>x<td>y</table>" "count(//tbody), count(//tr), count(//td), string(//td[2])"
     (1 1 2 "y"))
    ;; entities: named, numeric, the XML five, a non-breaking space
    ;; (the expected string carries U+00A0 where the source has &nbsp;
    ;; — written with CODE-CHAR so the fact is visible in the source)
    ("<p>a&nbsp;b &amp; &lt;c&gt; &copy; &#x41;</p>" "string(//p)"
     ,(format nil "a~Cb & <c> © A" (code-char #xA0)))
    ;; case folding of HTML names; SVG camelCase preserved
    ("<P CLASS=X><svg viewBox='0 0 1 1'/>" "local-name(//p), string(//p/@class), local-name(//*[local-name()='svg']/@*[1])"
     ("p" "X" "viewBox"))
    ;; xml:lang on an HTML element is in the XML namespace; xmlns:x binds x below; x:a is a no-namespace name in HTML content
    ("<div xml:lang='fr' xmlns:x='urn:x'><span x:a='1'/></div>"
     "string(//div/@xml:lang), namespace-uri(//div/@*[1]), count(//div/@*), namespace-uri-for-prefix('x', //span), local-name(//span/@*[1]), namespace-uri(//span/@*[1])"
     ("fr" "http://www.w3.org/XML/1998/namespace" 1 "urn:x" "x:a" ""))
    ;; foreign content: svg namespace on the element, xlink on the attribute, default binding is svg
    ("<svg xmlns='http://www.w3.org/2000/svg'><a xlink:href='#z'/></svg>"
     "namespace-uri(//*[local-name()='svg']), namespace-uri(//@*[local-name()='href']), local-name(//@*[local-name()='href']), namespace-uri-for-prefix('', //*[local-name()='a']), string-join(in-scope-prefixes(//*[local-name()='svg']), ',')"
     ("http://www.w3.org/2000/svg" "http://www.w3.org/1999/xlink" "href" "http://www.w3.org/2000/svg" ",xml"))
    ;; doctype is not a node; the comment before html is
    ("<!DOCTYPE html><!--c--><html><body>t</body></html>" "count(/node()), count(/comment()), string(/comment()), local-name(/*), namespace-uri(/*)"
     (2 1 "c" "html" "http://www.w3.org/1999/xhtml"))
    ;; attribute identity and document order: an attribute is ONE node
    ;; (cached per element), and it precedes its element's children.
    ;; NOT asserted: `//p << //p/@id`. DOCUMENT-ORDER-LESSP leaves an
    ;; element and its OWN attribute unordered for every backend (see
    ;; its docstring: "attributes remain unplaced"); the scaffold answers
    ;; false there too, measured 2026-09-02, so that is an engine-wide
    ;; gap and not this backend's.
    ("<p id='a'><b>x</b></p>" "//p/@id is //p/@id, count(//p/@id | //p/@id), //p/@id << //b, not(//b << //p/@id)"
     (t 1 t t))
    ;; string value of the document and of an element with mixed content; comments contribute nothing
    ("<div>a<!--x--><span>b</span>c</div>" "string(/), string(//div), string(//span)" ("abc" "abc" "b"))
    ;; head and body are supplied; their text is where the parser puts it
    ("<title>T</title><p>P" "local-name(/*/*[1]), local-name(/*/*[2]), string(//title), string(//body)"
     ("head" "body" "T" "P"))))

(defun run-fixtures (note)
  (let ((pass 0) (fail 0))
    (dolist (f *fixtures*)
      (destructuring-bind (html expr expected) f
        (let* ((got (handler-case (normalise (xq (parse-html html) expr))
                      (error (e) (format nil "ERROR ~A" e))))
               (ok (equal got expected)))
          (if ok (incf pass) (incf fail))
          (funcall note ok (format nil "fixture ~S" (subseq html 0 (min 40 (length html))))
                   (if ok expr (format nil "~A~%      expected ~S~%      got      ~S" expr expected got))))))
    (values pass fail)))

(defun run-raw-prefix-fixtures (note)
  "The raw NAMESPACE-URI-FOR-PREFIX at elements of an HTML document
   answers the generic's contract (internal record of 2026-11-11, decision of 2026-11-11; the expected
   values are internal record of 2026-11-11/s2-cells.tsv section C): the element's own
   namespace for \"\" and for NIL (the default prefix), the XML namespace
   for xml, the xmlns namespace for xmlns, a declared prefix where an
   xmlns:p attribute binds it, else NIL. No XPath reaches the raw
   generic, so it is called directly. Until internal record of 2026-11-11 the html5 method
   answered NIL for xmlns and for NIL."
  (let* ((doc (parse-html "<!DOCTYPE html><html><body><p xmlns:x='urn:p181:x'>t</p><svg><g/></svg></body></html>"))
         (find-el (lambda (name)
                    (labels ((walk (n)
                               (if (and (eq (funcall (sym "NODE-TYPE" "CL-XML-VOCABULARIES/DOM") n) :element)
                                        (equal (funcall (sym "LOCAL-NAME" "CL-XML-VOCABULARIES/DOM") n) name))
                                   n
                                   (some #'walk (funcall (sym "CHILD-NODES" "CL-XML-VOCABULARIES/DOM") n)))))
                      (walk doc))))
         (xml-ns "http://www.w3.org/XML/1998/namespace")
         (xmlns-ns "http://www.w3.org/2000/xmlns/")
         (pass 0) (fail 0))
    (dolist (f `(("p" ,+xhtml-namespace+ ,+xhtml-namespace+ ,xml-ns ,xmlns-ns "urn:p181:x" nil)
                 ("g" "http://www.w3.org/2000/svg" "http://www.w3.org/2000/svg" ,xml-ns ,xmlns-ns nil nil)))
      (destructuring-bind (name &rest expected) f
        (let* ((got (handler-case
                        (mapcar (lambda (p)
                                  (funcall (sym "NAMESPACE-URI-FOR-PREFIX" "CL-XML-VOCABULARIES/DOM")
                                           (funcall find-el name) p))
                                '("" nil "xml" "xmlns" "x" "z"))
                      (error (e) (format nil "ERROR ~A" e))))
               (ok (equal got expected)))
          (if ok (incf pass) (incf fail))
          (funcall note ok (format nil "raw prefix at ~A" name)
                   (if ok "\"\" NIL xml xmlns x z"
                       (format nil "\"\" NIL xml xmlns x z~%      expected ~S~%      got      ~S" expected got))))))
    (values pass fail)))

(defun run-xhtml-refusal-fixtures (note)
  "spec-convert's CONVERT refuses an XHTML page, one that begins with an
   XML declaration and an XHTML DOCTYPE, by SPEC-CONVERT:XHTML-INPUT, its
   report naming the XML recipe (specs/svg11-rec2e.xml's), and converts
   the same page without either half of that signature (decision of 2026-11-26,
   internal record of 2026-11-27; the SCXML 1.0 page, HTML Tidy's XHTML, converted with 222
   id values duplicated until then, internal record of 2026-11-26 F5). Strings, not
   retrievals, so the pin needs no specs/retrieved/. Returns (values PASS
   FAIL SKIP)."
  (let ((convert (sym "CONVERT" "SPEC-CONVERT"))
        (refusal (sym "XHTML-INPUT" "SPEC-CONVERT"))
        (decl "<?xml version=\"1.0\" encoding=\"UTF-8\"?>")
        (xhtml "<!DOCTYPE html PUBLIC \"-//W3C//DTD XHTML 1.0 Transitional//EN\" \"http://www.w3.org/TR/xhtml1/DTD/xhtml1-transitional.dtd\">")
        (page "<html xmlns=\"http://www.w3.org/1999/xhtml\"><head><title>t</title></head><body><p><a id=\"x\"/>text</p></body></html>")
        (pass 0) (fail 0))
    (unless convert
      (funcall note :skip "xhtml refusal" "spec-convert is not loaded")
      (return-from run-xhtml-refusal-fixtures (values 0 0 1)))
    (flet ((outcome (html)
             (handler-case (progn (funcall convert html) :converted)
               (error (e)
                 (if (and refusal (typep e refusal) (search "svg11-rec2e.xml" (princ-to-string e)))
                     :refused
                     (format nil "~S: ~A" (type-of e) e))))))
      (dolist (f `(("XML declaration and XHTML DOCTYPE" ,(format nil "~A~%~A~%~A" decl xhtml page) :refused)
                   ("XHTML DOCTYPE alone" ,(format nil "~A~%~A" xhtml page) :converted)
                   ("XML declaration and HTML5 DOCTYPE" ,(format nil "~A~%<!DOCTYPE html>~%~A" decl page) :converted)))
        (destructuring-bind (label html expected) f
          (let* ((got (outcome html))
                 (ok (eq got expected)))
            (if ok (incf pass) (incf fail))
            (funcall note ok (format nil "xhtml refusal: ~A" label)
                     (format nil "expected ~S, got ~A" expected got))))))
    (values pass fail 0)))

;;; ---------------------------------------------------------------
;;; the differential over the retrieved sources

(defun spec-dir ()
  (merge-pathnames "specs/" (asdf:system-source-directory :cl-xml-vocabularies)))

(defun signature (doc)
  (normalise
   (xq doc "count(//*), count(//@*), count(//text()), count(//comment()), string-length(string(/)), string-join(//*[@id][position() mod 97 = 1]/@id, ' '), string-join(distinct-values(//*/namespace-uri()), ' ')")))

(defun run-differential (note)
  "For each registered HTML-shaped document with a retrieval on disk:
   the live DOM and the converter route agree on SIGNATURE and on the
   semantic transform's output. Skips a document whose retrieval is
   absent, and one whose semantic stylesheet under specs/ is (SPEC-COPIES,
   internal record of 2026-12-01: the stylesheet is read when a document needs it, and named
   in the skip). Returns (values pass fail skip)."
  (let ((pass 0) (fail 0) (skip 0)
        (convert-file (sym "CONVERT-FILE" "SPEC-CONVERT"))
        (documents (and (sym "*DOCUMENTS*" "SPEC-CONVERT")
                        (symbol-value (sym "*DOCUMENTS*" "SPEC-CONVERT"))))
        (transform (sym "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT"))
        (sheets (make-hash-table :test 'equal)))
    (unless (and convert-file documents transform)
      (funcall note nil "differential" "spec-convert or the XSLT engine is not loaded")
      (return-from run-differential (values 0 0 1)))
    (flet ((sheet (name)
             ;; to-semantic-xhtml.xsl; to-semantic-rfc.xsl; the DocBook-XSL
             ;; generation's (RELAX NG's OASIS specifications)
             (or (gethash name sheets)
                 (setf (gethash name sheets)
                       (progn (spec-copies:require-copy name)
                              (scaffold-parse (merge-pathnames name (spec-dir))))))))
      (dolist (d documents)
        (destructuring-bind (key url encoding) d
          (declare (ignore url))
          (let ((path (merge-pathnames (concatenate 'string "retrieved/" key ".html") (spec-dir))))
            (cond
              ((not (probe-file path))
               (incf skip)
               (funcall note :skip key "no retrieval in specs/retrieved/"))
              (t
               (spec-copies:call-skipping-absent
                (lambda ()
                  (handler-case
                      (let* ((style (sheet (cond ((member key '("rfc3986" "rfc8089") :test #'string=) "to-semantic-rfc.xsl")
                                                 ((eql 0 (search "relaxng-" key)) "to-semantic-docbook.xsl")
                                                 (t "to-semantic-xhtml.xsl"))))
                             (live (parse-html path :encoding encoding))
                             (conv (scaffold-parse (funcall convert-file path :encoding encoding)))
                             (s1 (signature live)) (s2 (signature conv))
                             (params (list (cons "spec-key" key)))
                             (a (funcall transform style live :parameters params))
                             (b (funcall transform style conv :parameters params))
                             (sig-ok (equal s1 s2))
                             (tr-ok (string= a b)))
                        (if sig-ok (incf pass) (incf fail))
                        (funcall note sig-ok key (if sig-ok (format nil "signature agrees ~S" s1)
                                                     (format nil "signature: live ~S, converter ~S" s1 s2)))
                        (if tr-ok (incf pass) (incf fail))
                        (funcall note tr-ok key (if tr-ok (format nil "semantic transform identical (~D chars)" (length a))
                                                    (format nil "semantic transform differs at char ~A of ~D/~D"
                                                            (mismatch a b) (length a) (length b)))))
                    (error (e)
                      (incf fail)
                      (funcall note nil key (format nil "ERROR ~A" e)))))
                (lambda (copy)
                  (incf skip)
                  (funcall note :skip key (spec-copies:absent-reason copy))))))))))
    (values pass fail skip)))

(defun check (&key verbose)
  "Run the fixtures and the differential. Returns (values PASS FAIL SKIP)."
  (flet ((note (ok label detail)
           (when (or verbose (not (member ok '(t :skip))))
             (format t "~&  ~A  ~A — ~A~%"
                     (case ok ((t) "pass") (:skip "skip") (t "FAIL")) label detail))))
    (multiple-value-bind (p1 f1) (run-fixtures #'note)
      (multiple-value-bind (p3 f3) (run-raw-prefix-fixtures #'note)
        (multiple-value-bind (p4 f4 s4) (run-xhtml-refusal-fixtures #'note)
          (multiple-value-bind (p2 f2 s2) (run-differential #'note)
            (values (+ p1 p2 p3 p4) (+ f1 f2 f3 f4) (+ s2 s4))))))))
