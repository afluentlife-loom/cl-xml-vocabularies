;;;; result-delivery-guard.lisp — secondary results reach their URIs
;;;;
;;;; The gate suite for src/xslt/result-delivery.lisp and the inbound
;;;; zip: scheme handler (src/fn/uri-schemes.lisp): a transform run
;;;; with :DELIVER-RESULTS T writes each xsl:result-document to the
;;;; absolutized href (XSLT 3.0 §25.1) — files under a file: base
;;;; output URI, parts of a zip archive under a zip:/jar:/archive:
;;;; one — and the parts it did not write pass through byte for byte.
;;;; Every cell runs in a fresh temporary directory that is removed
;;;; afterwards. (check) returns (values pass fail).

(defpackage #:result-delivery-guard
  (:use #:cl)
  (:export #:check))

(in-package #:result-delivery-guard)

(defvar *pass* 0)
(defvar *fail* 0)
(defvar *verbose* nil)

(defun note (name ok &optional detail)
  (if ok (incf *pass*) (incf *fail*))
  (when (or *verbose* (not ok))
    (format t "~&  ~a  result-delivery ~a~@[ — ~a~]~%" (if ok "pass" "FAIL") name detail))
  ok)

(defun file-octets (path)
  "PATH's octets, or NIL when there is no such file — a cell about a
   file that was never written must FAIL, not crash the suite."
  (when (probe-file path)
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence v in)
        v))))

(defun file-text (path)
  (let ((o (file-octets path))) (and o (babel:octets-to-string o :encoding :utf-8))))

(defun fresh-dir ()
  (let ((dir (merge-pathnames (format nil "result-delivery-guard-~d/" (random 100000000))
                              (uiop:temporary-directory))))
    (ensure-directories-exist dir)
    dir))

(defun run (stylesheet &key base-output-uri)
  "The transform of STYLESHEET (a string) over a trivial source, with
   delivery on; returns the registry."
  (nth-value 2 (cl-xml-vocabularies/xslt:transform
                (cl-xml-vocabularies/dom:parse-xml (coerce stylesheet '(simple-array character (*))))
                (cl-xml-vocabularies/dom:parse-xml "<r/>")
                :base-output-uri base-output-uri
                :deliver-results t)))

(defparameter +ss-head+
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'><xsl:template match='/'>")
(defparameter +ss-tail+ "</xsl:template></xsl:stylesheet>")

(defun ss (&rest body) (format nil "~a~{~a~}~a" +ss-head+ body +ss-tail+))

(defun entry-text (entries name)
  "The named entry's text, or NIL when the archive has no such entry —
   so a cell about a part that was never written fails, not crashes."
  (let ((octets (cdr (assoc name entries :test #'equal))))
    (and octets (babel:octets-to-string octets :encoding :utf-8))))

(defun zip-entries (path)
  "The archive's entries as an alist name → octets."
  (let (out)
    (unless (probe-file path) (return-from zip-entries nil))
    (zip:with-zipfile (zf path)
      (zip:do-zipfile-entries (name entry zf)
        (push (cons name (zip:zipfile-entry-contents entry)) out)))
    (nreverse out)))

(defun write-zip (path entries)
  (zip:with-output-to-zipfile (out path :if-exists :supersede)
    (loop for (name . octets) in entries
          do (flexi-streams:with-input-from-sequence (in octets)
               (zip:write-zipentry out name in :deflate t
                                                :file-write-date (get-universal-time))))))

(defun check-files (dir)
  (let ((base (cl-xml-vocabularies/fn::path-to-file-uri (namestring dir))))
    (run (ss "<xsl:result-document href='out/a.xml' omit-xml-declaration='yes'><xsl:element name='a'>x</xsl:element></xsl:result-document>"
             "<xsl:result-document href='b.txt' method='text'>hello</xsl:result-document>"
             "<xsl:result-document href='l.txt' method='text' encoding='iso-8859-1'>&#xE1;</xsl:result-document>")
         :base-output-uri base)
    (note "file: a nested href is written with its directory created"
          (equal (file-text (merge-pathnames "out/a.xml" dir)) "<a>x</a>")
          (and (probe-file (merge-pathnames "out/a.xml" dir)) (file-text (merge-pathnames "out/a.xml" dir))))
    (note "file: method=text delivers the text"
          (equal (file-text (merge-pathnames "b.txt" dir)) "hello"))
    (note "file: encoding= governs the octets (SESU0007 door; &#xE1; is ONE octet in iso-8859-1)"
          (equalp (file-octets (merge-pathnames "l.txt" dir)) #(#xE1)))
    ;; The principal result is never delivered: an href-less raw JSON
    ;; result registers under "" and no file named "" appears.
    (let ((before (length (uiop:directory-files dir))))
      (run (ss "<xsl:result-document method='json'><xsl:sequence select=\"map{'a':1}\"/></xsl:result-document>")
           :base-output-uri base)
      (note "file: the principal (registry \"\") is the caller's, not delivered"
            (= before (length (uiop:directory-files dir)))))
    ;; No base output URI: a relative href is a path relative to the
    ;; current directory.
    (let ((*default-pathname-defaults* dir))
      (run (ss "<xsl:result-document href='rel.txt' method='text'>r</xsl:result-document>"))
      (note "file: with no base output URI a relative href is a relative path"
            (equal (file-text (merge-pathnames "rel.txt" dir)) "r")))))

(defun check-zip (dir)
  (let* ((archive (merge-pathnames "doc.zip" dir))
         (one (babel:string-to-octets "<one/>" :encoding :utf-8))
         (two (babel:string-to-octets "<two/>" :encoding :utf-8)))
    (write-zip archive (list (cons "one.xml" one) (cons "w/two.xml" two)))
    (run (ss (format nil "<xsl:result-document href='zip:file:~a!/w/two.xml' omit-xml-declaration='yes'><xsl:element name='two'>new</xsl:element></xsl:result-document>"
                     (namestring archive))
             "<xsl:result-document href='three.txt' method='text'>3</xsl:result-document>")
         :base-output-uri (format nil "zip:file:~a!/w/" (namestring archive)))
    (let ((entries (zip-entries archive)))
      (note "zip: an untouched part passes through byte for byte"
            (equalp (cdr (assoc "one.xml" entries :test #'equal)) one))
      (note "zip: the part the transform wrote is replaced"
            (equal (entry-text entries "w/two.xml") "<two>new</two>"))
      (note "zip: a relative href resolves inside the archive against a zip: base"
            (equal (entry-text entries "w/three.txt") "3"))
      (note "zip: no entry is duplicated by the rewrite"
            (= 3 (length entries)) (mapcar #'car entries)))
    (note "zip: no temporary file is left beside the archive"
          (= 1 (length (uiop:directory-files dir))) (uiop:directory-files dir))
    ;; An absent archive is created; Saxon's archive: spelling.
    (let ((new (merge-pathnames "fresh.zip" dir)))
      (run (ss (format nil "<xsl:result-document href='archive://~a!p/q.txt' method='text'>q</xsl:result-document>"
                       (namestring new))))
      (note "zip: an absent archive is created (archive: spelling, part p/q.txt)"
            (and (probe-file new)
                 (equal (entry-text (zip-entries new) "p/q.txt") "q"))))))

(defun check-uris ()
  (flet ((parse= (uri path part)
           (multiple-value-bind (p q) (cl-xml-vocabularies/xslt:parse-archive-part-uri uri)
             (and (equal (and p (namestring p)) path) (equal q part)))))
    (note "uri: zip:file:/a/b.zip!/w/d.xml (oXygen)" (parse= "zip:file:/a/b.zip!/w/d.xml" "/a/b.zip" "w/d.xml"))
    (note "uri: jar:file:///a/b.zip!/w/d.xml" (parse= "jar:file:///a/b.zip!/w/d.xml" "/a/b.zip" "w/d.xml"))
    (note "uri: archive:///a/b.zip!w/d.xml (Saxon)" (parse= "archive:///a/b.zip!w/d.xml" "/a/b.zip" "w/d.xml"))
    (note "uri: the archive itself has no part" (parse= "zip:file:/a/b.zip!/" "/a/b.zip" nil))
    (note "uri: a file: URI is no archive part"
          (null (cl-xml-vocabularies/xslt:parse-archive-part-uri "file:///a/b.xml")))
    (note "uri: ../ merges against the base's part"
          (equal (cl-xml-vocabularies/xslt:absolutize-result-uri "../d.xml" "zip:file:/a.zip!/w/x/")
                 "zip:file:/a.zip!/w/d.xml"))
    (note "uri: an absolute href ignores the base"
          (equal (cl-xml-vocabularies/xslt:absolutize-result-uri "file:///o.xml" "zip:file:/a.zip!/w/")
                 "file:///o.xml"))
    (note "uri: a relative href against a file: base"
          (equal (cl-xml-vocabularies/xslt:absolutize-result-uri "o.xml" "file:///d/base.xml")
                 "file:///d/o.xml"))))

(defun check-refusals (dir)
  ;; The known-bad cells: a scheme nobody delivers, an encoding nobody
  ;; encodes — each must REFUSE, not write.
  (flet ((refuses (name thunk)
           (let ((err (block try
                        (handler-bind ((error (lambda (c) (return-from try c))))
                          (funcall thunk)
                          nil))))
             (note name err (and (null err) "no error was raised")))))
    (refuses "refuse: an ftp: href has no delivery handler"
             (lambda () (run (ss "<xsl:result-document href='ftp://h/x.xml'><x/></xsl:result-document>"))))
    ;; Two results, the FIRST deliverable and the second refused: the
    ;; first must not have been written either — delivery buffers and
    ;; commits, it does not write as it goes.
    (refuses "refuse: an unsupported encoding is SESU0007"
             ;; Delivery goes in href order: `a.xml' is serialized and
             ;; delivered BEFORE `z.xml' is refused (the first cut had
             ;; e.xml < f.xml, and the eager-write variant passed).
             (lambda () (run (ss "<xsl:result-document href='a.xml'><x/></xsl:result-document>"
                                 "<xsl:result-document href='z.xml' encoding='no-such-encoding'><x/></xsl:result-document>")
                             :base-output-uri (cl-xml-vocabularies/fn::path-to-file-uri (namestring dir)))))
    (note "refuse: nothing was written by the refused transform, not even its first result"
          (and (null (probe-file (merge-pathnames "z.xml" dir)))
               (null (probe-file (merge-pathnames "a.xml" dir)))))))

(defun run-string (expr &key (method "text"))
  "The principal result of a one-value-of stylesheet over EXPR, as a
   string — the inbound cells' XPath evaluator. An error is returned
   as its text, so a variant that makes the engine raise reads as a
   red cell, not a dead suite."
  (block run
    (handler-bind ((error (lambda (c) (return-from run (format nil "ERROR: ~a" c)))))
      (run-string-1 expr method))))

(defun run-string-1 (expr method)
  (cl-xml-vocabularies/xslt:transform-to-string
   (cl-xml-vocabularies/dom:parse-xml
    (coerce (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:xs='http://www.w3.org/2001/XMLSchema'><xsl:output method='~a'/><xsl:template match='/'><xsl:value-of select=\"~a\"/></xsl:template></xsl:stylesheet>"
                    method expr)
            '(simple-array character (*))))
   (cl-xml-vocabularies/dom:parse-xml "<r/>")))

(defun check-inbound (dir)
  "The zip: scheme READ: fn:doc, doc-available, collection,
   unparsed-text, unparsed-binary over a part, fn:resolve-uri against a
   part's base URI, and a read-modify-write round trip on one archive."
  (let* ((archive (merge-pathnames "in.zip" dir))
         (p (namestring archive))
         (u (lambda (part) (format nil "zip:file:~a!/~a" p part))))
    (write-zip archive (list (cons "one.xml" (babel:string-to-octets "<one a='1'>hello</one>" :encoding :utf-8))
                             (cons "w/two.xml" (babel:string-to-octets "<two/>" :encoding :utf-8))
                             (cons "t.txt" (babel:string-to-octets "hé" :encoding :utf-8))
                             (cons "b.bin" (coerce #(1 2 3) '(vector (unsigned-byte 8))))))
    (note "in: fn:doc reads a part (zip:file:…!/one.xml)"
          (equal (run-string (format nil "string(doc('~a')/one/@a)" (funcall u "one.xml"))) "1"))
    (note "in: the document's base URI is the part's URI"
          (equal (run-string (format nil "base-uri(doc('~a'))" (funcall u "one.xml"))) (funcall u "one.xml")))
    (note "in: the jar: spelling reads the same part"
          (equal (run-string (format nil "name(doc('jar:file:~a!/w/two.xml')/*)" p)) "two"))
    (note "in: doc-available is true for a present part"
          (equal (run-string (format nil "doc-available('~a')" (funcall u "w/two.xml"))) "true"))
    (note "in: doc-available is false for an absent part (control)"
          (equal (run-string (format nil "doc-available('~a')" (funcall u "nope.xml"))) "false"))
    (note "in: doc-available is false for an absent archive (control)"
          (equal (run-string (format nil "doc-available('zip:file:~a!/one.xml')" (namestring (merge-pathnames "absent.zip" dir)))) "false"))
    (note "in: collection over the archive lists every part"
          (equal (run-string (format nil "count(collection('zip:file:~a!/'))" p)) "4"))
    (note "in: collection's URIs keep the spelling, in archive order"
          (equal (run-string (format nil "collection('zip:file:~a')[1]" p)) (funcall u "one.xml")))
    (note "in: unparsed-text reads a part as UTF-8"
          (equal (run-string (format nil "unparsed-text('~a')" (funcall u "t.txt"))) "hé"))
    (note "in: unparsed-text honours the encoding argument"
          (equal (run-string (format nil "unparsed-text('~a', 'iso-8859-1')" (funcall u "t.txt"))) "hÃ©"))
    ;; No standard XPath function exposes the fifth shape (EXPath's
    ;; unparsed-binary is not in F&O 3.1), so the dispatcher is asked
    ;; directly.
    (note "in: the unparsed-binary shape yields the part's octets"
          (equalp (cl-xml-vocabularies/fn::dispatch-uri-unparsed-binary (funcall u "b.bin")) #(1 2 3)))
    (note "in: resolve-uri merges a relative reference into the base's archive"
          (equal (run-string (format nil "string(resolve-uri('../one.xml', '~a'))" (funcall u "w/two.xml")))
                 (funcall u "one.xml")))
    (note "in: resolve-uri against a part document's base URI stays in the archive"
          (equal (run-string (format nil "string(resolve-uri('x.xml', base-uri(doc('~a'))))" (funcall u "w/two.xml")))
                 (funcall u "w/x.xml")))
    (note "in: an absolute zip: reference resolves to itself"
          (equal (run-string (format nil "string(resolve-uri('~a', 'file:///d/base.xml'))" (funcall u "one.xml")))
                 (funcall u "one.xml")))
    ;; Read and written in ONE transformation is XTDE1500 — XSLT 3.0
    ;; §25.2: `It is a dynamic error for a stylesheet to write to an
    ;; external resource and read from the same resource during a single
    ;; transformation, if the same absolute URI is used to access the
    ;; resource in both cases.' Until internal record of 2026-11-30 a read inside the writing
    ;; instruction's body was not seen, and this cell's round trip did
    ;; exactly that.
    (note "in+out: one.xml read inside the instruction writing it is XTDE1500"
          (let ((m (handler-case
                       (progn (run (ss (format nil "<xsl:result-document href='~a' omit-xml-declaration='yes'><xsl:element name='one'><xsl:attribute name='a' select=\"doc('~a')/one/@a + 1\"/></xsl:element></xsl:result-document>"
                                               (funcall u "one.xml") (funcall u "one.xml"))))
                              "no error")
                     (error (c) (princ-to-string c)))))
            (and (search "XTDE1500" m) t))
          (zip-entries archive))
    ;; Read-modify-write on one archive across two transformations: the
    ;; first reads one.xml's a (1), the second writes it back with a="2";
    ;; the next read sees 2.
    (let ((a (run-string (format nil "string(doc('~a')/one/@a)" (funcall u "one.xml")))))
      (run (ss (format nil "<xsl:result-document href='~a' omit-xml-declaration='yes'><xsl:element name='one'><xsl:attribute name='a' select='~a + 1'/></xsl:element></xsl:result-document>"
                       (funcall u "one.xml") a))))
    (note "in+out: a read-modify-write round trip on one archive"
          (equal (run-string (format nil "string(doc('~a')/one/@a)" (funcall u "one.xml"))) "2"))
    (note "in+out: the round trip left the other parts in place"
          (= 4 (length (zip-entries archive))) (mapcar #'car (zip-entries archive)))))

(defun central-directory-names (path)
  "The entry names of the zip at PATH in CENTRAL DIRECTORY order, read from
   the file's bytes — the oracle for archive order, independent of the zip
   library, whose reader files the directory in an EQUAL hash table (and
   whose ZIP:DO-ZIPFILE-ENTRIES is that table's order, the host's:
   internal record of 2026-12-14). The end record's directory offset and count, then one
   46-byte header per entry (name length at 28, extra at 30, comment at
   32). Names are read as ISO-8859-1; the cells' names are ASCII."
  (let* ((octets (file-octets path))
         (n (length octets)))
    (flet ((u16 (i) (logior (aref octets i) (ash (aref octets (1+ i)) 8)))
           (u32 (i) (logior (aref octets i) (ash (aref octets (+ i 1)) 8)
                            (ash (aref octets (+ i 2)) 16) (ash (aref octets (+ i 3)) 24))))
      (let ((eocd (loop for i from (- n 22) downto 0
                        when (= (u32 i) #x06054b50) return i)))
        (when eocd
          (loop with p = (u32 (+ eocd 16))
                repeat (u16 (+ eocd 10))
                while (= (u32 p) #x02014b50)
                collect (let ((len (u16 (+ p 28))))
                          (prog1 (map 'string #'code-char (subseq octets (+ p 46) (+ p 46 len)))
                            (setf p (+ p 46 len (u16 (+ p 30)) (u16 (+ p 32))))))))))))

(defun check-archive-order (dir)
  "ARCHIVE ORDER at each door that promises or shows it (internal record of 2026-12-14): the
   archive layer's PART-NAMES (`in archive order'), fn:collection over a
   zip: archive, and xsl:result-document's rewrite of an existing archive,
   whose passed-through entries keep their order — an ODF or EPUB
   `mimetype' entry first. Forty entries, so a host table's order differs
   from the archive's where the host's tables do not iterate in insertion
   order (Clozure CL); on SBCL they coincide, and these cells pin that
   they keep coinciding. The oracle is CENTRAL-DIRECTORY-NAMES, the file's
   own bytes, never the zip library's table."
  (let* ((archive (merge-pathnames "ordered.zip" dir))
         (p (namestring archive))
         (names (cons "mimetype"
                      (loop for i below 39
                            collect (format nil "d~2,'0d/p~2,'0d.xml" (mod (* i 17) 39) i))))
         (target (nth 10 names)))
    (write-zip archive (mapcar (lambda (n) (cons n (babel:string-to-octets
                                                     (if (equal n "mimetype")
                                                         "application/epub+zip"
                                                         (format nil "<p n='~a'/>" n))
                                                     :encoding :utf-8)))
                               names))
    (note "order: the oracle reads the archive in the order it was written (control)"
          (equal (central-directory-names archive) names))
    (let ((open (find-symbol "OPEN-PACKAGE" "CL-XML-VOCABULARIES/ARCHIVE"))
          (part-names (find-symbol "PART-NAMES" "CL-XML-VOCABULARIES/ARCHIVE"))
          (close (find-symbol "CLOSE-PACKAGE" "CL-XML-VOCABULARIES/ARCHIVE")))
      (if (and open part-names close)
          (let* ((pkg (funcall open archive))
                 (got (unwind-protect (funcall part-names pkg) (funcall close pkg))))
            (note "order: ARCHIVE:PART-NAMES lists the parts in archive order"
                  (equal got (mapcar (lambda (n) (concatenate 'string "/" n)) names))
                  got))
          (note "order: ARCHIVE:PART-NAMES lists the parts in archive order" nil
                "the archive layer (cl-xml-vocabularies/ooxml) is not loaded")))
    (let ((got (run-string (format nil "string-join(collection('zip:file:~a!/') ! substring-after(., '!/'), ',')" p))))
      (note "order: fn:collection lists a zip: archive's parts in archive order"
            (equal got (format nil "~{~a~^,~}" names))
            got))
    (run (ss (format nil "<xsl:result-document href='zip:file:~a!/~a' omit-xml-declaration='yes'><xsl:element name='p'>new</xsl:element></xsl:result-document>"
                     p target)))
    (let ((after (central-directory-names archive)))
      (note "order: an archive rewritten by xsl:result-document keeps its mimetype entry first"
            (equal (first after) "mimetype")
            (first after))
      (note "order: the rewrite passes untouched entries through in archive order, the delivered part after them"
            (equal after (append (remove target names :test #'equal) (list target)))
            after))))

(defun check (&key verbose)
  (let ((*pass* 0) (*fail* 0) (*verbose* verbose)
        (dir (fresh-dir)))
    (unwind-protect
         (progn
           (check-uris)
           (check-files dir)
           (check-zip (let ((d (merge-pathnames "zip/" dir))) (ensure-directories-exist d) d))
           (check-refusals (let ((d (merge-pathnames "refuse/" dir))) (ensure-directories-exist d) d))
           (check-inbound (let ((d (merge-pathnames "in/" dir))) (ensure-directories-exist d) d))
           (check-archive-order (let ((d (merge-pathnames "order/" dir))) (ensure-directories-exist d) d)))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))
    (format t "~&result-delivery: pass ~a fail ~a~%" *pass* *fail*)
    (values *pass* *fail*)))
