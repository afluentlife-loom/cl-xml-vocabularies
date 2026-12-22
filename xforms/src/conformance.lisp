;;;; xforms/src/conformance.lisp — THE CONFORMANCE TABLE: every XForms 1.1
;;;; control × every compiler target (AppKit, SwiftUI, HTML), each cell
;;;; emitted, emitted with a named limitation, or not emitted with the
;;;; reason (intel-xsw X3, 2026-10-22; the design note's Q10,
;;;; docs/backlog/xforms-compiler.xhtml).
;;;;
;;;; GENERATED, NEVER BY HAND. Each emitter reports on itself: its
;;;; conformance output (appkit.xsl $output, swiftui.xsl and html.xsl $part
;;;; "conformance") is read from the same shape functions its real output
;;;; is written by. This file compiles ONE probe form — every kind at top
;;;; level, and every kind again inside a repeat's template — runs the
;;;; three reports over it, and folds each kind's two readings into its
;;;; cell: the top level's status, worsened to "limited" by what the kind
;;;; loses inside a repeat. WRITE-CONFORMANCE-TABLE puts the table into the
;;;; design note between its two markers; the gate suite XSW3 holds the
;;;; note to a fresh generation and each cell to its floor
;;;; (data/conformance-floor.sexp), so a cell moves only towards emitted.

(in-package #:cl-xml-vocabularies-xforms)

(defparameter +conformance-kinds+
  '("input" "secret" "textarea" "output" "range" "select1" "select" "upload"
    "trigger" "submit" "group" "repeat" "switch")
  "The rows: the form controls of XForms 1.1 §8.1 and the containers of
   XForms 1.1 §9.")

(defparameter +conformance-targets+ '(:appkit :swiftui :html)
  "The columns: the three compiler targets (the design note's decision of
   2026-10-15: .xib, SwiftUI, HTML).")

(defparameter +conformance-probe-controls+
  "<xf:input ref='p:t'><xf:label>Input</xf:label></xf:input>
   <xf:secret ref='p:t'><xf:label>Secret</xf:label></xf:secret>
   <xf:textarea ref='p:t'><xf:label>Textarea</xf:label></xf:textarea>
   <xf:output ref='p:t'><xf:label>Output</xf:label></xf:output>
   <xf:range ref='p:n' start='0' end='10' step='1'><xf:label>Range</xf:label></xf:range>
   <xf:select1 ref='p:t'><xf:label>Select1</xf:label><xf:item><xf:label>A</xf:label><xf:value>a</xf:value></xf:item></xf:select1>
   <xf:select ref='p:t'><xf:label>Select</xf:label><xf:item><xf:label>A</xf:label><xf:value>a</xf:value></xf:item></xf:select>
   <xf:upload ref='p:t'><xf:label>Upload</xf:label></xf:upload>
   <xf:trigger><xf:label>Trigger</xf:label></xf:trigger>
   <xf:submit submission='s'><xf:label>Submit</xf:label></xf:submit>
   <xf:group><xf:label>Group</xf:label><xf:output ref='p:t'/></xf:group>
   <xf:repeat nodeset='p:i'><xf:output ref='p:t'/></xf:repeat>
   <xf:switch><xf:case id='~a'><xf:output ref='p:t'/></xf:case></xf:switch>"
  "One of each kind, its case's id the one format directive: the probe
   writes this twice, at top level and inside a repeat.")

(defun conformance-probe ()
  "The probe form: +CONFORMANCE-PROBE-CONTROLS+ at top level and again in a
   repeat's template, over one instance (p: urn:cl-xml-vocabularies:xforms-
   conformance-probe)."
  (dom:parse-xml
   (coerce
    (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:p='urn:cl-xml-vocabularies:xforms-conformance-probe'><h:head><xf:model><xf:instance><p:o><p:t>a</p:t><p:n>1</p:n><p:i><p:t>a</p:t><p:n>1</p:n><p:i/></p:i></p:o></xf:instance><xf:submission id='s'/></xf:model></h:head><h:body>~a<xf:repeat nodeset='p:i'>~a</xf:repeat></h:body></h:html>"
            (format nil +conformance-probe-controls+ "top")
            (format nil +conformance-probe-controls+ "inner"))
    '(simple-array character (*)))))

(defun emitter-conformance (target ir)
  "TARGET's emitter's report on itself over IR, a document: <conformance
   target=…><element key= kind= in-repeat= status=><reason text=…/>…
   </element>…<common text=…/>…</conformance>."
  (dom:parse-xml
   (coerce (ecase target
             (:appkit (emit-appkit ir :output :conformance))
             (:swiftui (emit-swiftui ir :part :conformance))
             (:html (emit-html ir :part :conformance)))
           '(simple-array character (*)))))

(defun conformance-rank (status)
  "STATUS's place on the one way a cell may move: not-emitted, limited,
   emitted."
  (position status '("not-emitted" "limited" "emitted") :test #'string=))

(defun conformance-readings (report kind in-repeat)
  "The first element of KIND in REPORT at top level (IN-REPEAT NIL) or
   inside a repeat: (STATUS REASONS), or NIL."
  (let ((e (find-if (lambda (e) (and (equal (attr e "kind") kind)
                                     (equal (attr e "in-repeat") (if in-repeat "true" "false"))))
                    (named-children (nav:document-element report) "element"))))
    (and e (list (attr e "status")
                 (mapcar (lambda (r) (attr r "text")) (named-children e "reason"))))))

(defun conformance-cell (report kind)
  "KIND's cell in one target's REPORT: (STATUS REASONS). The top level's
   reading, and — when the kind is emitted there — what it loses inside a
   repeat, each such reason prefixed \"in a repeat: \" and the cell
   limited."
  (destructuring-bind (&optional (status "not-emitted") (reasons '("not in the probe")))
      (conformance-readings report kind nil)
    (let* ((inner (conformance-readings report kind t))
           (lost (and inner (string/= status "not-emitted")
                      (remove-if (lambda (r) (member r reasons :test #'string=)) (second inner)))))
      (if lost
          (list "limited" (append reasons (mapcar (lambda (r) (if (search "in a repeat" r) r (concatenate 'string "in a repeat: " r)))
                                                  lost)))
          (list status reasons)))))

(defun conformance-table ()
  "The table: (:ROWS ((KIND (TARGET STATUS REASONS) …) …) :COMMON ((TARGET
   TEXTS) …)), every kind of +CONFORMANCE-KINDS+ × every target of
   +CONFORMANCE-TARGETS+, from the emitters' reports over CONFORMANCE-PROBE."
  (let* ((ir (compile-form (conformance-probe)))
         (reports (mapcar (lambda (target) (cons target (emitter-conformance target ir))) +conformance-targets+)))
    (list :rows (loop for kind in +conformance-kinds+
                      collect (cons kind (loop for (target . report) in reports
                                               collect (cons target (conformance-cell report kind)))))
          :common (loop for (target . report) in reports
                        collect (list target (mapcar (lambda (c) (attr c "text"))
                                                     (named-children (nav:document-element report) "common")))))))

(defun conformance-text (text)
  "TEXT escaped for XHTML element content."
  (with-output-to-string (out)
    (loop for c across text
          do (case c (#\& (write-string "&amp;" out)) (#\< (write-string "&lt;" out)) (#\> (write-string "&gt;" out))
                   (t (write-char c out))))))

(defparameter +conformance-target-names+ '((:appkit . "AppKit") (:swiftui . "SwiftUI") (:html . "HTML")))

(defun conformance-cell-xhtml (status reasons)
  (format nil "<td class=\"~a\">~a</td>" status
          (conformance-text
           (cond ((string= status "emitted") "emitted")
                 ((string= status "limited") (format nil "emitted with a named limitation: ~{~a~^; ~}" reasons))
                 (t (format nil "not emitted: ~{~a~^; ~}" reasons))))))

(defun conformance-table-xhtml (&optional (table (conformance-table)))
  "TABLE as the design note's XHTML: a table, a row per kind, a column per
   target, and a paragraph per target of what every emitted control
   shares."
  (with-output-to-string (out)
    (format out "<table id=\"conformance-cells\">~%      <tr><th>control</th>~{<th>~a</th>~}</tr>~%"
            (mapcar (lambda (target) (cdr (assoc target +conformance-target-names+))) +conformance-targets+))
    (loop for (kind . cells) in (getf table :rows)
          do (format out "      <tr><td>~a</td>~{~a~}</tr>~%" kind
                     (loop for (nil status reasons) in cells collect (conformance-cell-xhtml status reasons))))
    (format out "    </table>~%")
    (loop for (target texts) in (getf table :common)
          do (format out "    <p>Every control ~a emits: ~a.</p>~%"
                     (cdr (assoc target +conformance-target-names+))
                     (conformance-text (format nil "~{~a~^; ~}" texts))))
    ;; the row style each target draws each kind in (form-layout.xsl)
    (format out "    <table id=\"conformance-rows\">~%      <tr><th>row style</th>~{<th>~a</th>~}<th>UIKit</th></tr>~%"
            (mapcar (lambda (target) (cdr (assoc target +conformance-target-names+))) +conformance-targets+))
    (loop for (kind . cells) in (conformance-row-styles)
          do (format out "      <tr><td>~a</td>~{<td>~a</td>~}</tr>~%" kind
                     (loop for (nil row) in cells collect (if (string= row "") "—" row))))
    (format out "    </table>~%")))

(defun conformance-row-styles ()
  "Each kind's ROW STYLE (xforms/emit/form-layout.xsl: where its label
   stands, beside or above its value) as each emitter reports it at top
   level over CONFORMANCE-PROBE, UIKit's beside the three columns: ((KIND
   (TARGET ROW) …) …), ROW \"\" where the target does not emit the kind."
  (let* ((ir (compile-form (conformance-probe)))
         (reports (append (mapcar (lambda (target) (cons target (emitter-conformance target ir))) +conformance-targets+)
                          (list (cons :uikit (dom:parse-xml (coerce (emit-uikit ir :output :conformance)
                                                                    '(simple-array character (*)))))))))
    (loop for kind in +conformance-kinds+
          collect (cons kind
                        (loop for (target . report) in reports
                              for e = (find-if (lambda (e) (and (equal (attr e "kind") kind)
                                                                (equal (attr e "in-repeat") "false")))
                                               (named-children (nav:document-element report) "element"))
                              collect (list target (if (and e (string/= (attr e "status") "not-emitted"))
                                                       (or (attr e "row") "")
                                                       "")))))))

(defparameter +conformance-begin+
  "<!-- conformance-table: generated by (cl-xml-vocabularies-xforms:write-conformance-table), never by hand -->"
  "The marker the table follows in the design note.")

(defparameter +conformance-end+ "<!-- /conformance-table -->"
  "The marker the table precedes in the design note.")

(defun design-note-path ()
  "The XForms compiler's design note, docs/backlog/xforms-compiler.xhtml."
  (asdf:system-relative-pathname "cl-xml-vocabularies" "docs/backlog/xforms-compiler.xhtml"))

(defun note-conformance-region (text)
  "The text between TEXT's two conformance-table markers, or NIL."
  (let* ((b (search +conformance-begin+ text))
         (e (and b (search +conformance-end+ text :start2 b))))
    (and e (string-trim '(#\Newline #\Space) (subseq text (+ b (length +conformance-begin+)) e)))))

(defun write-conformance-table (&optional (path (design-note-path)))
  "Regenerate the conformance table into the design note at PATH, between
   its markers (which must be there). Returns the table's XHTML."
  (let* ((text (uiop:read-file-string path))
         (b (search +conformance-begin+ text))
         (e (and b (search +conformance-end+ text :start2 b)))
         (xhtml (conformance-table-xhtml)))
    (unless e (error "~a has no conformance-table markers" path))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (subseq text 0 (+ b (length +conformance-begin+))) out)
      (format out "~%    ~a~%    " (string-trim '(#\Newline #\Space) xhtml))
      (write-string (subseq text e) out))
    xhtml))
