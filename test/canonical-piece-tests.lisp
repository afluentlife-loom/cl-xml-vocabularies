;;;; canonical-piece-tests.lisp — the canonical piece document and the
;;;; CL x Swift x Rust parity matrix (docs/canonical-piece-document.xhtml,
;;;; the size-contracts item's parity section; afl-pm, 2026-10-22).
;;;;
;;;; P1's cells assemble their bytes from the specification's layout
;;;; (canonical-piece-document section 3) with %CPT-LAYOUT below, written from the
;;;; document and sharing nothing with the engine's writer: a writer and a
;;;; reader that drifted together would still agree with each other, and
;;;; these cells would not.

(in-package #:cl-xml-vocabularies/test)

(defconstant +cpt-none+ #xFFFFFFFF)

(defun %cpt-u32 (n)
  (list (ldb (byte 8 0) n) (ldb (byte 8 8) n) (ldb (byte 8 16) n) (ldb (byte 8 24) n)))

(defun %cpt-str (string)
  (let ((octets (coerce (sb-ext:string-to-octets string :external-format :utf-8) 'list)))
    (append (%cpt-u32 (length octets)) octets)))

(defun %cpt-layout (&key (magic '(#x89 #x58 #x50 #x44 #x0D #x0A #x1A #x0A))
                         (version 1) (convention "xdm-nodes/1")
                         names records namespaces (content "") counts)
  "Octets laid out as canonical-piece-document section 3 says, from literal
   tables: NAMES (prefix uri local), RECORDS (kind parent name offset
   length), NAMESPACES (element prefix uri), CONTENT a string or a list of
   octets. COUNTS overrides the four header counts."
  (let ((content (if (stringp content)
                     (coerce (sb-ext:string-to-octets content :external-format :utf-8) 'list)
                     content)))
    (coerce
     (append magic (%cpt-u32 version) (%cpt-str convention)
             (mapcan #'%cpt-u32
                     (or counts (list (length records) (length names)
                                      (length namespaces) (length content))))
             (loop for (p u l) in names append (append (%cpt-str p) (%cpt-str u) (%cpt-str l)))
             (loop for r in records append (mapcan #'%cpt-u32 r))
             (loop for (e p u) in namespaces append (append (%cpt-u32 e) (%cpt-str p) (%cpt-str u)))
             content)
     '(vector (unsigned-byte 8)))))

(defun %cpt-example (&rest overrides)
  "The specification's worked example, <a x=\"1\">t</a> (section 7), with any of
   %CPT-LAYOUT's keywords overridden."
  (apply #'%cpt-layout
         (append overrides
                 (list :names '(("" "" "a") ("" "" "x"))
                       :records `((9 ,+cpt-none+ ,+cpt-none+ 0 0) (1 0 0 0 0)
                                  (2 1 1 0 1) (3 1 ,+cpt-none+ 1 1))
                       :content "1t"))))

(defun %cpt-verdict (octets)
  "\"accepted\", or the refusal's reason word; any other condition is
   named as such, so a raising cell is a failed cell."
  (handler-case (progn (cl-xml-vocabularies/canonical-piece:decode-canonical-piece octets)
                       "accepted")
    (cl-xml-vocabularies/canonical-piece:canonical-piece-refused (c)
      (cl-xml-vocabularies/canonical-piece:canonical-piece-refused-reason c))
    (error (e) (format nil "raised ~a" (type-of e)))))

(defparameter +canonical-piece-format-cells+
  (let ((n +cpt-none+)
        (example (%cpt-example)))
    (list
     (list "the worked example" example "accepted")
     (list "magic: first octet 0"
           (%cpt-example :magic '(0 #x58 #x50 #x44 #x0D #x0A #x1A #x0A)) "bad-magic")
     (list "version 2" (%cpt-example :version 2) "bad-version")
     (list "convention xdm-nodes/2" (%cpt-example :convention "xdm-nodes/2") "bad-convention")
     (list "the last octet missing" (subseq example 0 (1- (length example))) "truncated")
     (list "one octet after the content"
           (concatenate '(vector (unsigned-byte 8)) example #(0)) "trailing-octets")
     (list "a node count past the bytes"
           (%cpt-example :counts '(400 2 0 2)) "truncated")
     (list "ill-formed UTF-8 in content"
           (%cpt-layout :names '(("" "" "a"))
                        :records `((9 ,n ,n 0 0) (1 0 0 0 0) (3 1 ,n 0 2))
                        :content '(#x31 #xFF))
           "bad-utf8")
     (list "kind 4 (a DOM CDATA section) is not a kind"
           (%cpt-layout :names '(("" "" "a")) :records `((9 ,n ,n 0 0) (1 0 0 0 0) (4 1 ,n 0 1))
                        :content "t")
           "bad-kind")
     (list "record 0 an element"
           (%cpt-layout :names '(("" "" "a")) :records `((1 ,n 0 0 0))) "bad-kind")
     (list "a parent after its child"
           (%cpt-layout :names '(("" "" "a")) :records `((9 ,n ,n 0 0) (1 0 0 0 0) (3 3 ,n 0 1))
                        :content "t")
           "bad-parent")
     (list "a child of a closed element"
           (%cpt-layout :names '(("" "" "a") ("" "" "b"))
                        :records `((9 ,n ,n 0 0) (1 0 0 0 0) (1 1 1 0 0) (1 1 1 0 0) (3 2 ,n 0 1))
                        :content "t")
           "bad-parent")
     (list "an attribute after a text child"
           (%cpt-layout :names '(("" "" "a") ("" "" "x"))
                        :records `((9 ,n ,n 0 0) (1 0 0 0 0) (3 1 ,n 0 1) (2 1 1 1 1))
                        :content "t1")
           "attribute-out-of-place")
     (list "a text node with a name"
           (%cpt-layout :names '(("" "" "a")) :records `((9 ,n ,n 0 0) (1 0 0 0 0) (3 1 0 0 1))
                        :content "t")
           "bad-name")
     (list "a PI target in a namespace"
           (%cpt-layout :names '(("" "" "a") ("p" "urn:afl-pm-p" "pi"))
                        :records `((9 ,n ,n 0 0) (1 0 0 0 0) (7 1 1 0 1))
                        :namespaces '((1 "p" "urn:afl-pm-p"))
                        :content "d")
           "bad-name")
     (list "the name table out of first-use order"
           (%cpt-layout :names '(("" "" "x") ("" "" "a"))
                        :records `((9 ,n ,n 0 0) (1 0 1 0 0) (2 1 0 0 1))
                        :content "1")
           "name-order")
     (list "an unused name"
           (%cpt-layout :names '(("" "" "a") ("" "" "x"))
                        :records `((9 ,n ,n 0 0) (1 0 0 0 0)))
           "name-order")
     (list "the same attribute twice"
           (%cpt-layout :names '(("" "" "a") ("" "" "x"))
                        :records `((9 ,n ,n 0 0) (1 0 0 0 0) (2 1 1 0 1) (2 1 1 1 1))
                        :content "12")
           "duplicate-attribute")
     (list "an empty text node"
           (%cpt-example :records `((9 ,n ,n 0 0) (1 0 0 0 0) (2 1 1 0 1) (3 1 ,n 1 0))
                         :content "1")
           "empty-text")
     (list "two adjacent text siblings"
           (%cpt-layout :names '(("" "" "a"))
                        :records `((9 ,n ,n 0 0) (1 0 0 0 0) (3 1 ,n 0 1) (3 1 ,n 1 1))
                        :content "tu")
           "adjacent-text")
     (list "text either side of an element is not adjacent"
           (%cpt-layout :names '(("" "" "a") ("" "" "b"))
                        :records `((9 ,n ,n 0 0) (1 0 0 0 0) (3 1 ,n 0 1) (1 1 1 1 0) (3 1 ,n 1 1))
                        :content "tu")
           "accepted")
     (list "an offset that is not the running total"
           (%cpt-example :records `((9 ,n ,n 0 0) (1 0 0 0 0) (2 1 1 1 1) (3 1 ,n 0 1)))
           "content-offset")
     (list "an element with content"
           (%cpt-layout :names '(("" "" "a")) :records `((9 ,n ,n 0 0) (1 0 0 0 1)) :content "t")
           "content-offset")
     (list "a namespace binding on an attribute"
           (%cpt-example :namespaces '((2 "p" "urn:afl-pm-p")))
           "namespace-owner")
     (list "namespace bindings out of prefix order"
           (%cpt-example :namespaces '((1 "q" "urn:afl-pm-q") (1 "p" "urn:afl-pm-p")))
           "namespace-order")
     (list "a binding that is no difference from the parent's scope"
           (%cpt-example :namespaces '((1 "" "")))
           "bad-namespace")
     (list "the xml prefix bound"
           (%cpt-example :namespaces '((1 "xml" "http://www.w3.org/XML/1998/namespace")))
           "bad-namespace")
     (list "an element prefix with no binding"
           (%cpt-layout :names '(("p" "urn:afl-pm-p" "a")) :records `((9 ,n ,n 0 0) (1 0 0 0 0)))
           "unbound-prefix")
     (list "an element prefix bound on the element"
           (%cpt-layout :names '(("p" "urn:afl-pm-p" "a")) :records `((9 ,n ,n 0 0) (1 0 0 0 0))
                        :namespaces '((1 "p" "urn:afl-pm-p")))
           "accepted")
     (list "an unprefixed attribute in a namespace"
           (%cpt-layout :names '(("" "" "a") ("" "urn:afl-pm-p" "x"))
                        :records `((9 ,n ,n 0 0) (1 0 0 0 0) (2 1 1 0 1))
                        :content "1")
           "unbound-prefix")
     (list "xml:lang needs no binding"
           (%cpt-layout :names '(("" "" "a") ("xml" "http://www.w3.org/XML/1998/namespace" "lang"))
                        :records `((9 ,n ,n 0 0) (1 0 0 0 0) (2 1 1 0 2))
                        :content "en")
           "accepted")))
  "Each reason word of canonical-piece-document section 6 by a literal document
   that has that defect and no earlier one, plus the accepted twins that
   show each check is not refusing everything.")

(defun test-xquery-reader-canonical-piece-format ()
  "P1 (afl-pm): the canonical piece document's verifier against the
   specification. The worked example decodes to the tables section 7 states, and
   each refusal reason of section 6 is raised by its literal cell, each cell in
   its own handler."
  (format t "~%--- canonical piece document: the format (P1) ---~%")
  (loop for (label octets expected) in +canonical-piece-format-cells+
        do (check (format nil "canonical piece: ~a" label) expected (%cpt-verdict octets)
                  :test #'string=))
  (let ((decoded (handler-case
                     (cl-xml-vocabularies/canonical-piece:decode-canonical-piece (%cpt-example))
                   (error (e) e))))
    (check "canonical piece: the worked example's tables (canonical-piece-document section 7)"
           '(#(("" "" "a") ("" "" "x")) #(9 1 2 3) (nil nil "1" "t"))
           (if (typep decoded 'error)
               (princ-to-string decoded)
               (list (cl-xml-vocabularies/canonical-piece:cp-names decoded)
                     (cl-xml-vocabularies/canonical-piece:cp-kinds decoded)
                     (loop for i below 4
                           collect (cl-xml-vocabularies/canonical-piece:canonical-piece-text
                                    decoded i))))
           :test #'equalp)))

;;; ── P2: the writers and the reader

(defun %cpt-vector-dir ()
  (asdf:system-relative-pathname :cl-xml-vocabularies "test/data/canonical-piece/"))

(defun %cpt-file-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s)
      v)))

(defun %cpt-vectors ()
  "(name xml-path expected-octets) for each test vector the specification
   ships (canonical-piece-document section 7), sorted by name."
  (sort (loop for xml in (directory (merge-pathnames "*.xml" (%cpt-vector-dir)))
              collect (list (pathname-name xml) xml
                            (%cpt-file-octets (make-pathname :type "xpd" :defaults xml))))
        #'string< :key #'first))

(defun %cpt-difference (want thunk)
  "\"equal\", or where the octets THUNK makes first differ from WANT, or
   the condition it raised: each cell's own handler."
  (handler-case (or (cl-xml-vocabularies/canonical-piece:canonical-piece-first-difference
                     want (funcall thunk))
                    "equal")
    (error (e) (format nil "raised ~a: ~a" (type-of e) e))))

(defun test-xquery-reader-canonical-piece-writers ()
  "P2 (afl-pm): the CL writer and reader against the specification's
   vectors. The worked example is the literal of section 7; each vector's
   bytes were checked equal to the Swift and Rust writers' when they were
   committed (the internal-subset vector against Rust's: the Swift port
   refuses it, a P4 lead). Every vector is written from the scaffold, from
   the piece table, and from the reader's own result: three paths, one
   answer. A late attribute is written in its place (section 4)."
  (format t "~%--- canonical piece document: writers and reader (P2) ---~%")
  (check "canonical piece writer: the worked example (canonical-piece-document section 7)"
         "equal"
         (%cpt-difference (%cpt-example)
                          (lambda ()
                            (cl-xml-vocabularies/canonical-piece:write-canonical-piece
                             (nav:parse-xml "<a x=\"1\">t</a>"))))
         :test #'string=)
  (loop for (name xml want) in (%cpt-vectors)
        do (let ((xml xml))
             (check (format nil "canonical piece writer: ~a from the scaffold" name) "equal"
                    (%cpt-difference want (lambda ()
                                            (cl-xml-vocabularies/canonical-piece:write-canonical-piece
                                             (nav:parse-xml xml))))
                    :test #'string=)
             (check (format nil "canonical piece writer: ~a from the piece table" name) "equal"
                    (%cpt-difference want (lambda ()
                                            (cl-xml-vocabularies/canonical-piece:write-canonical-piece
                                             (nav:pd-from-scaffold (nav:parse-xml xml)))))
                    :test #'string=)
             (check (format nil "canonical piece reader: ~a read and written back" name) "equal"
                    (%cpt-difference want (lambda ()
                                            (cl-xml-vocabularies/canonical-piece:write-canonical-piece
                                             (cl-xml-vocabularies/canonical-piece:read-canonical-piece want))))
                    :test #'string=)))
  (check "canonical piece writer: ten vectors" 10 (length (%cpt-vectors)))
  (check "canonical piece writer: a late attribute is written in its place"
         "equal"
         (%cpt-difference
          (cl-xml-vocabularies/canonical-piece:write-canonical-piece
           (nav:parse-xml "<a x='1' late='2'><c/></a>"))
          (lambda ()
            (let ((b (nav:make-piece-builder)))
              (nav:pb-start-element b "" "a" "")
              (nav:pb-add-attribute b "" "x" "" "1")
              (nav:pb-start-element b "" "c" "")
              (nav:pb-end-element b)
              (nav:pb-add-attribute b "" "late" "" "2")
              (nav:pb-end-element b)
              (cl-xml-vocabularies/canonical-piece:write-canonical-piece
               (nav:piece-builder-root b)))))
         :test #'string=)
  (check "canonical piece reader: the namespaces vector serialises as its bindings say"
         "<r xmlns=\"urn:afl-pm-d\" xmlns:p=\"urn:afl-pm-p\"><p:e p:a=\"v\" b=\"w\"/><f xmlns=\"\"><g/><h xmlns:q=\"urn:afl-pm-q\" q:x=\"1\"/></f><p:i xmlns:p=\"urn:afl-pm-p2\"/></r>"
         (handler-case
             (cl-xml-vocabularies/canonical-piece:canonical-piece-xml
              (third (find "namespaces" (%cpt-vectors) :key #'first :test #'string=)))
           (error (e) (format nil "raised ~a" e)))
         :test #'string=))

(defparameter +canonical-piece-matrix-booked+
  '(;; The vectors, three engines (measured 2026-10-22, afl-pm P3):
    ;; - the Swift port's scaffold refuses an internal subset that
    ;;   declares an entity, which XML 1.0 §5.1 obliges a non-validating
    ;;   processor to read: its row is n/a for that vector;
    ;; - its serializer writes a newline in an attribute value as itself,
    ;;   where Serialization 3.1 §5 says a NL "in attribute nodes MUST be
    ;;   output" as "&#xA;": every row's cell in its column differs.
    (:swift :cl "internal-subset" :n/a) (:swift :swift "internal-subset" :n/a)
    (:swift :rust "internal-subset" :n/a)
    (:cl :swift "attribute-values" :differs) (:swift :swift "attribute-values" :differs)
    (:rust :swift "attribute-values" :differs)
    ;; The corpus sample: an XML 1.1 document whose U+0001 the consumer
    ;; cannot write as XML 1.0 (the CL serializer raises SERE0006; the
    ;; Swift and Rust serializers write it raw, and the CL scaffold then
    ;; refuses their output, XML 1.0 §2.2).
    (:cl :cl "xml-version-03" :error)
    ;; The corpus sample: unparsed-text's xutf-16.xml is text after an XML
    ;; declaration, with no document element (XML 1.0 §2.1 [1] document),
    ;; so no producer has a tree to write.
    (:cl :cl "xutf-16" :n/a))
  "Each cell of the parity matrix that is known not to be EQUAL, as
   (producer consumer document outcome). The suite fails on an unbooked
   disagreement AND on a stale booking, so a fix in any engine is seen.")

(defun %cpt-matrix (documents engines)
  (uiop:symbol-call "CANONICAL-PIECE-MATRIX" "RUN" documents :engines engines))

(defun %cpt-not-equal (result)
  "RESULT's cells that are not EQUAL, as (producer consumer name outcome),
   sorted."
  (sort (loop for (p c doc outcome) in (getf result :cells)
              unless (eq outcome :equal)
                collect (list p c (pathname-name doc) outcome))
        #'string< :key (lambda (cell) (format nil "~s" cell))))

(defun %cpt-booked (engines names)
  "The bookings among ENGINES for documents named NAMES, sorted as
   %CPT-NOT-EQUAL sorts."
  (sort (remove-if-not (lambda (b)
                         (and (member (first b) engines) (member (second b) engines)
                              (member (third b) names :test #'string=)))
                       (copy-list +canonical-piece-matrix-booked+))
        #'string< :key (lambda (cell) (format nil "~s" cell))))

(defun test-xquery-reader-canonical-piece-matrix ()
  "P3 (afl-pm): the parity matrix (tools/canonical-piece-matrix.lisp) as a
   gate suite. The CL leg runs always: the CL engine as producer and
   consumer over the specification's vectors and a deterministic sample of
   the XSLT 3.0 corpus (every 25th document), each cell equal except the
   booked ones. The Swift and Rust legs run when XPD_SWIFT / XPD_RUST name
   their `xpd' executables, over the vectors, all nine cells; when one is
   absent the suite prints a SKIP line with the reason, never a silent
   pass."
  (format t "~%--- canonical piece document: the parity matrix (P3) ---~%")
  (unless (find-package "CANONICAL-PIECE-MATRIX")
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/canonical-piece-matrix.lisp")))
  (let* ((vectors (mapcar #'second (%cpt-vectors)))
         (vector-names (mapcar #'pathname-name vectors))
         (sample (handler-case
                     (uiop:symbol-call "CANONICAL-PIECE-MATRIX" "CORPUS" :workload nil :sample 25)
                   (error () nil)))
         (documents (append vectors sample)))
    (check "canonical piece matrix: the corpus sample is there" t (> (length sample) 90))
    (let ((result (handler-case (%cpt-matrix documents '(:cl))
                    (error (e) (format nil "raised ~a" e)))))
      (check "canonical piece matrix: cl x cl, every cell equal or booked"
             (%cpt-booked '(:cl) (mapcar #'pathname-name documents))
             (if (stringp result) result (%cpt-not-equal result))
             :test #'equal))
    (let ((external '()))
      (dolist (engine '(:swift :rust))
        (multiple-value-bind (command why)
            (uiop:symbol-call "CANONICAL-PIECE-MATRIX" "ENGINE-AVAILABLE" engine)
          (if command
              (push engine external)
              (format t "~&  [canonical-piece-matrix SKIP] ~(~a~) leg: ~a~%" engine why))))
      (when external
        (let* ((engines (cons :cl (reverse external)))
               (booked (%cpt-booked engines vector-names))
               (result (handler-case (%cpt-matrix vectors engines)
                         (error (e) (format nil "raised ~a" e)))))
          (check (format nil "canonical piece matrix: ~(~{~a~^ x ~}~) over the vectors, every cell equal or booked"
                         engines)
                 booked
                 (if (stringp result) result (%cpt-not-equal result))
                 :test #'equal)
          (check "canonical piece matrix: each producer's bytes are CL's, but for its booked n/a rows"
                 (remove-duplicates (loop for (p nil name o) in booked
                                          when (eq o :n/a) collect (list p name))
                                    :test #'equal)
                 (if (stringp result)
                     result
                     (remove-duplicates (loop for (p doc o) in (getf result :producers)
                                              unless (eq o :equal)
                                                collect (list p (pathname-name doc)))
                                        :test #'equal))
                 :test #'equal))))))

(defun %cpt-stp (xml)
  "XML, an inline string, parsed by the STP door (NAV:PARSE-FILE-TO-STP
   reads a file, so the string goes through a temporary one)."
  (let ((path (merge-pathnames (format nil "afl-pm-stp-~d-~d.xml" (get-universal-time) (random 1000000))
                               (uiop:temporary-directory))))
    (with-open-file (s path :direction :output :external-format :utf-8 :if-exists :supersede)
      (write-string xml s))
    (unwind-protect (nav:parse-file-to-stp path)
      (delete-file path))))

(defparameter +canonical-piece-stp-cells+
  '(;; XDM 3.1 §6.2.3: namespace nodes from [in-scope namespaces], which
    ;; holds a prefix an attribute of the element uses like any other.
    ("an attribute-only prefix is in scope, top level"
     "<h xmlns:q='urn:afl-pm-q' q:x='1'/>"
     "in-scope-prefixes(/h)[. = 'q']" "q")
    ("an attribute-only prefix is in scope, nested"
     "<r><h xmlns:q='urn:afl-pm-q' q:x='1'/></r>"
     "in-scope-prefixes(/r/h)[. = 'q']" "q")
    ("an attribute-only prefix is in scope on a descendant"
     "<r><h xmlns:q='urn:afl-pm-q' q:x='1'><k/></h></r>"
     "string(namespace-uri-for-prefix('q', /r/h/k))" "urn:afl-pm-q")
    ("the nearer attribute-only binding wins"
     "<r xmlns:q='urn:afl-pm-a'><h xmlns:q='urn:afl-pm-b' q:x='1'/></r>"
     "string(namespace-uri-for-prefix('q', /r/h))" "urn:afl-pm-b")
    ;; XDM 3.1 §6.7: `Text Nodes that would be adjacent must be combined
    ;; into a single Text Node'.
    ("CDATA joins its neighbours: one text node, top level"
     "<m>a<![CDATA[b]]>c</m>"
     "count(/m/text())" "1")
    ("CDATA joins its neighbours: one text node, nested"
     "<r><m>a<![CDATA[b]]>c</m></r>"
     "string(/r/m/text()[1])" "abc")
    ("text either side of an element stays two"
     "<m>a<![CDATA[b]]><i/>c</m>"
     "string-join(/m/text(), '|')" "ab|c"))
  "(label xml xpath expected): the two STP-backend repairs of afl-pm P4,
   each as an XPath over the STP tree of an inline document, with top-level
   and nested twins.")

(defun test-xquery-reader-canonical-piece-parity-fixes ()
  "P4 (afl-pm): what the parity matrix found on the CL side, repaired.
   The canonical writer is a fourth CL store's check: the STP backend
   (NAV:PARSE-FILE-TO-STP) wrote three of the ten vectors differently.
   Two were defects, repaired at their owners: an attribute-only namespace
   binding was missing from the in-scope namespaces
   (%NOTE-ATTRIBUTE-PREFIXES; XDM 3.1 §6.2.3), and a CDATA section was a
   text node of its own (%MERGE-ADJACENT-TEXT; XDM 3.1 §6.7). The third is
   not: STP lists DTD-defaulted attributes first, and attribute order is
   implementation-dependent in XDM, so internal-subset is booked here and
   only the format pins it. Each repair is also an XPath cell over an
   inline document, in its own handler."
  (format t "~%--- canonical piece document: the CL side's repairs (P4) ---~%")
  (loop for (label xml xpath expected) in +canonical-piece-stp-cells+
        do (check (format nil "STP backend: ~a" label) expected
                  (handler-case
                      ;; A singleton comes back as the item itself.
                      (let ((r (cl-xml-vocabularies/eval:evaluate-xpath
                                xpath :environment (cl-xml-vocabularies/eval:make-environment
                                                    :context-item (%cpt-stp xml)))))
                        (format nil "~{~a~^ ~}" (mapcar #'princ-to-string (if (listp r) r (list r)))))
                    (error (e) (format nil "raised ~a: ~a" (type-of e) e)))
                  :test #'string=))
  ;; The alist excludes the implicit xml binding (its contract), and an
  ;; xml:lang attribute does not put it back.
  (check "STP backend: xml:lang adds no xml binding to the in-scope alist"
         nil
         (handler-case
             (assoc "xml" (nav:in-scope-namespace-bindings
                           (first (nav:child-nodes (%cpt-stp "<h xml:lang='en'/>"))))
                    :test #'equal)
           (error (e) (format nil "raised ~a" e))))
  (loop for (name xml want) in (%cpt-vectors)
        do (let ((xml xml))
             (check (format nil "canonical piece writer: ~a from an STP tree" name)
                    (if (string= name "internal-subset")
                        "/d[1]/@plain: (2 1 (\"\" \"\" \"plain\") \"mine\" NIL) vs (2 1 (\"\" \"\" \"fixed\") \"f\" NIL)"
                        "equal")
                    (%cpt-difference want (lambda ()
                                            (cl-xml-vocabularies/canonical-piece:write-canonical-piece
                                             (nav:parse-file-to-stp xml))))
                    :test #'string=))))
