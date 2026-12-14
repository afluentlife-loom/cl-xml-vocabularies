;;;; test/docx-splice-tests.lisp — DOCX:SPLICE-TEXT-RANGE held by the gate.
;;;;
;;;; WHY. src/docx and src/archive had no test file and no gate suite. The
;;;; OfficeCLI trial (2026-11-14) showed, through its run-level view of a
;;;; substituted docx, that a splice spanning several runs left the middle
;;;; and last runs in place with empty text: valid WordprocessingML, but
;;;; formatting for no text that every later run-level reader sees. The
;;;; splice now removes a run it empties; these cells hold that, and the
;;;; behaviour around it the substituter depends on.
;;;;
;;;; Each cell is one paragraph, parsed with FXML exactly as
;;;; ARCHIVE::LOAD-PART-DOCUMENT parses a part, spliced, then judged by its
;;;; text and by the runs left: each run as (TEXT FORMATTING...), where
;;;; FORMATTING is the local names under <w:rPr> and :TAB for a <w:tab>.
;;;;
;;;; And three line-end cells (internal record of 2026-11-14, decision of 2026-11-13): ARCHIVE:PART over a
;;;; synthetic .docx whose part holds CR LF, CR and CR NEL reads them as
;;;; XML 1.0 §2.11 does, the part parsed from its octets
;;;; (%DOCX-PART-LINE-END-CELLS).

(in-package #:cl-xml-vocabularies/test)

(defparameter +docx-splice-wml-ns+
  "http://schemas.openxmlformats.org/wordprocessingml/2006/main")

(defun %docx-splice-paragraph (runs-xml)
  "Parse a <w:p> holding RUNS-XML; return the paragraph element. Its UTF-8
   octets are parsed, as ARCHIVE::LOAD-PART-DOCUMENT parses a part's
   (internal record of 2026-11-14)."
  (let ((doc (fxml:parse
              (sb-ext:string-to-octets
               (format nil "<w:p xmlns:w=\"~a\">~a</w:p>" +docx-splice-wml-ns+ runs-xml)
               :external-format :utf-8)
              (fxml.rune-dom:make-dom-builder))))
    (fxml.dom:document-element doc)))

(defun %docx-splice-runs (paragraph)
  "The runs left in PARAGRAPH, each (TEXT FORMATTING...)."
  (loop for r across (fxml.dom:get-elements-by-tag-name-ns paragraph +docx-splice-wml-ns+ "r")
        collect
        (let ((text "") (marks '()))
          (loop for c across (fxml.dom:child-nodes r)
                when (eq (fxml.dom:node-type c) :element)
                  do (let ((name (fxml.dom:local-name c)))
                       (cond ((equal name "t")
                              (setf text (concatenate 'string text
                                                      (if (fxml.dom:has-child-nodes c)
                                                          (fxml.dom:data (fxml.dom:first-child c))
                                                          ""))))
                             ((equal name "tab") (push :tab marks))
                             ((equal name "rPr")
                              (loop for f across (fxml.dom:child-nodes c)
                                    when (eq (fxml.dom:node-type f) :element)
                                      do (push (fxml.dom:local-name f) marks))))))
          (cons text (nreverse marks)))))

(defun %docx-r (text &rest marks)
  (format nil "<w:r>~@[<w:rPr>~{<w:~a/>~}</w:rPr>~]<w:t xml:space=\"preserve\">~a</w:t></w:r>"
          marks text))

(defparameter +docx-splice-cells+
  ;; (LABEL RUNS-XML SPLICES EXPECTED-TEXT EXPECTED-RUNS)
  ;; SPLICES: (START END REPLACEMENT)..., applied in order given
  `(("spanning four runs: the anchor keeps its formatting, the emptied runs go"
     ,(concatenate 'string (%docx-r "Operator: ") (%docx-r "[OPER" "b")
                   (%docx-r "ATOR " "i") (%docx-r "NAME]") (%docx-r " holds AOC."))
     ((10 25 "Acme Air"))
     "Operator: Acme Air holds AOC."
     (("Operator: ") ("Acme Air" "b") (" holds AOC.")))
    ("spanning with a suffix: the last run keeps its suffix"
     ,(concatenate 'string (%docx-r "a[X" "b") (%docx-r "Y" "i") (%docx-r "Z]b"))
     ((1 6 "q"))
     "aqb"
     (("aq" "b") ("b")))
    ("within one run: no run is removed"
     ,(concatenate 'string (%docx-r "Base [BASE] here."))
     ((5 11 "YSSY"))
     "Base YSSY here."
     (("Base YSSY here.")))
    ("an empty replacement of a whole run removes that run"
     ,(concatenate 'string (%docx-r "keep ") (%docx-r "[GONE]" "b") (%docx-r " end"))
     ((5 11 ""))
     "keep  end"
     (("keep ") (" end")))
    ("a run holding a tab loses its emptied text but keeps the run"
     ,(concatenate 'string (%docx-r "x")
                   "<w:r><w:rPr><w:b/></w:rPr><w:tab/><w:t>[P]</w:t></w:r>"
                   (%docx-r "y"))
     ((1 4 ""))
     "xy"
     (("x") ("" "b" :tab) ("y")))
    ("two placeholders, rightmost first, each spanning"
     ,(concatenate 'string (%docx-r "[A") (%docx-r "A] and [" "b") (%docx-r "B]"))
     ((9 12 "2") (0 4 "1"))
     "1 and 2"
     (("1") (" and 2" "b")))))

(defun %docx-part-line-end-cells ()
  "internal record of 2026-11-14 (decision of 2026-11-13): a part's line ends read as XML 1.0 §2.11 reads
   them, through ARCHIVE:PART on a SYNTHETIC .docx written here (never
   client material) whose /word/document.xml holds `x EOL y' in an
   attribute and in text. A list of (LABEL OK GOT WANT), GOT and WANT each
   (TEXT-CODES ATTRIBUTE-CODES) of the code points between `x' and ` y': a
   CR LF and a lone CR become a LF (one space in the attribute, §3.3.3),
   CR NEL a LF then the NEL a 1.0 document keeps. Until internal record of 2026-11-14 the part
   was decoded to a Lisp string and FXML's string parse kept the CR.

   THE FILES ARE WRITTEN IN A SUBDIRECTORY THE CELL MAKES of the temporary
   directory — under the gate, CALL-WITH-PROCESS-TEMPORARY-DIRECTORY's own —
   and its first cell is that it was made (internal record of 2026-11-15, decision of 2026-11-14). internal record of 2026-11-14
   first named that directory by UIOP:TMPIZE-PATHNAME, which reserves its
   name by creating a FILE of it, so the directory could not be made
   anywhere; RUN-SUITE-FN's report, cut to 80 characters, ended inside
   cxv-PID, and the cell wrote two loose files instead. The name here is
   plain."
  (let* ((dir (merge-pathnames (format nil "p300-docx-~36r/" (random (expt 36 8) (make-random-state t)))
                               (uiop:temporary-directory)))
         (made (handler-case (and (ensure-directories-exist dir) (probe-file dir) t)
                 (error (c) (princ-to-string c))))
         (src (merge-pathnames "document.xml" dir))
         (zip (merge-pathnames "synthetic.docx" dir)))
    (unwind-protect
         (cons (list "the cell's own subdirectory, made in the temporary directory"
                     (eq made t) made t)
               (when (eq made t)
                 (loop for (label eol want) in `(("CR LF" ,(coerce '(#\Return #\Newline) 'string) ((10) (32)))
                                                 ("CR" ,(string #\Return) ((10) (32)))
                                                 ("CR NEL" ,(coerce (list #\Return (code-char #x85)) 'string)
                                                  ((10 #x85) (32 #x85))))
                       collect
                       (progn
                         (with-open-file (o src :direction :output :element-type '(unsigned-byte 8)
                                                :if-exists :supersede)
                           (write-sequence (sb-ext:string-to-octets
                                            (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?><r a=\"x~a y\">x~a y</r>"
                                                    eol eol)
                                            :external-format :utf-8)
                                           o))
                         (zip:with-output-to-zipfile (z zip :if-exists :supersede)
                           (zip:write-zipentry z "word/document.xml" src))
                         (flet ((between (s)
                                  (map 'list #'char-code (subseq s (1+ (position #\x s)) (search " y" s :from-end t)))))
                           (let* ((pkg (cl-xml-vocabularies/archive:open-package zip :format :docx))
                                  (got (unwind-protect
                                            (let ((r (fxml.dom:document-element
                                                      (cl-xml-vocabularies/archive:part pkg "/word/document.xml"))))
                                              (list (between (fxml.dom:data (fxml.dom:first-child r)))
                                                    (between (fxml.dom:get-attribute r "a"))))
                                         (cl-xml-vocabularies/archive:close-package pkg))))
                             (list (format nil "archive part line end ~a" label) (equal got want) got want)))))))
      (ignore-errors (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))

(defun run-docx-splice-tests (&key (stream *standard-output*))
  "The gate suite docx-splice: every +DOCX-SPLICE-CELLS+ cell and the part
   line-end cells (%DOCX-PART-LINE-END-CELLS). Returns PASS FAIL."
  (let ((pass 0) (fail 0))
    (loop for (label runs-xml splices want-text want-runs) in +docx-splice-cells+
          do (let* ((p (%docx-splice-paragraph runs-xml)))
               (loop for (s e r) in splices
                     do (cl-xml-vocabularies/docx:splice-text-range p s e r))
               (let ((got-text (cl-xml-vocabularies/docx:paragraph-text p))
                     (got-runs (%docx-splice-runs p)))
                 (if (and (equal got-text want-text) (equal got-runs want-runs))
                     (incf pass)
                     (progn
                       (incf fail)
                       (format stream "~&  docx-splice FAIL ~a~%    text ~s want ~s~%    runs ~s~%    want ~s~%"
                               label got-text want-text got-runs want-runs))))))
    (loop for (label ok got want) in (%docx-part-line-end-cells)
          do (if ok
                 (incf pass)
                 (progn
                   (incf fail)
                   (format stream "~&  docx-splice FAIL ~a~%    got ~s want ~s~%" label got want))))
    (format stream "~&  docx-splice: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))
