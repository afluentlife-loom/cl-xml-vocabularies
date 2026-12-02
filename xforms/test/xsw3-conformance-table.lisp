;;;; xforms/test/xsw3-conformance-table.lisp — intel-xsw X3 (2026-10-22):
;;;; ONE CONFORMANCE TABLE, every control × every target (AppKit, SwiftUI,
;;;; HTML), generated from the emitters' own reports
;;;; (xforms/src/conformance.lisp) into the design note
;;;; (docs/backlog/xforms-compiler.xhtml, section 4.6).
;;;;
;;;; Three claims:
;;;;   1. THE NOTE IS GENERATED — its table, between the two markers, equals
;;;;      a fresh generation: nobody edited it by hand, and no emitter moved
;;;;      without the note following;
;;;;   2. A CELL MOVES ONLY TOWARDS EMITTED — every cell at its floor
;;;;      (data/conformance-floor.sexp): below it is a control lost; above
;;;;      it, the floor is raised in the same commit;
;;;;   3. EACH REPORT TELLS THE TRUTH — over the probe form, every element
;;;;      an emitter reports not emitted carries that emitter's own marker
;;;;      in its real output (the manifest's <unemitted>, the view's or the
;;;;      page's "not emitted" comment), every other one carries none, and
;;;;      every named limitation SwiftUI and HTML report is the comment
;;;;      beside the control in their output.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xsw3-floor ()
  (with-open-file (in (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "data/conformance-floor.sexp"))
    (let ((*read-eval* nil)) (read in))))

(defun xsw3-elements (report)
  "REPORT's elements as (KEY KIND STATUS REASONS)."
  (mapcar (lambda (e) (list (xf::attr e "key") (xf::attr e "kind") (xf::attr e "status")
                            (mapcar (lambda (r) (xf::attr r "text")) (xf::named-children e "reason"))))
          (xf::named-children (nav:document-element report) "element")))

(defun xsw3-marked-p (target key ir outputs)
  "Does TARGET's real output (OUTPUTS, a plist of its texts) mark KEY not
   emitted? AppKit: an <unemitted> for KEY, or for the outermost switch
   around it; SwiftUI: the view's comment; HTML: the page's comment."
  (ecase target
    (:appkit (let ((switch (first (xi2-strings (format nil "string((//*[@key = '~a']/ancestor::switch)[1]/@key)" key) ir))))
               (and (xi2-strings (format nil "//unemitted[@key = ('~a', '~a')]" key switch) (getf outputs :manifest)) t)))
    (:swiftui (and (search (format nil "// not emitted: ~a (" key) (getf outputs :view)) t))
    (:html (and (search (format nil "<!-- not emitted: ~a (" key) (getf outputs :page)) t))))

(defun xsw3-truth-cells ()
  (let* ((ir (xf:compile-form (xf:conformance-probe)))
         (outputs (list :manifest (xi2-parse (xf:emit-appkit ir :output :manifest))
                        :view (xf:emit-swiftui ir :part :view)
                        :page (xf:emit-html ir))))
    (dolist (target xf:+conformance-targets+)
      (let ((target target)
            (elements (handler-case (xsw3-elements (xf:emitter-conformance target ir))
                        (error (e) (check (format nil "xsw3 ~(~a~)'s report (raised: ~a)" target e) t nil) nil))))
        (xi2-check (format nil "xsw3 ~(~a~): every element it reports not emitted is marked so in its output, and no other" target)
                   '()
                   (lambda () (loop for (key kind status) in elements
                                    unless (eq (string= status "not-emitted") (xsw3-marked-p target key ir outputs))
                                      collect (list key kind status))))
        (unless (eq target :appkit)
          (xi2-check (format nil "xsw3 ~(~a~): every named limitation it reports is the comment beside its control" target)
                     '()
                     (lambda () (loop with text = (if (eq target :swiftui) (getf outputs :view) (getf outputs :page))
                                      for (key nil status reasons) in elements
                                      when (string= status "limited")
                                        append (loop for r in reasons
                                                     unless (search (format nil "limitation: ~a (~a)"
                                                                            (if (eq target :html) (xf::conformance-text r) r) key)
                                                                    text)
                                                       collect (list key r))))))))))

(defun test-xquery-reader-xsw3-conformance-table ()
  "intel-xsw X3 (2026-10-22): the conformance table — generated into the
   design note, every cell at its floor, each emitter's report true to its
   output."
  (format t "~%--- XSW3: the conformance table (every control x every target) ---~%")
  (let ((table (handler-case (xf:conformance-table)
                 (error (e) (check (format nil "xsw3 the table (raised: ~a)" e) t nil) nil))))
    (when table
      (xi2-check "xsw3 the design note's table is a fresh generation (write-conformance-table), never edited by hand"
                 (string-trim '(#\Newline #\Space) (xf:conformance-table-xhtml table))
                 (lambda () (xf:note-conformance-region (uiop:read-file-string (xf:design-note-path)))))
      (xi2-check "xsw3 the table has every kind and every target"
                 (list (length xf:+conformance-kinds+) (length xf:+conformance-targets+))
                 (lambda () (list (length (getf table :rows)) (length (rest (first (getf table :rows)))))))
      (loop for (kind . cells) in (xsw3-floor)
            do (loop for (target floor) in cells
                     do (let* ((now (second (assoc target (rest (assoc kind (getf table :rows) :test #'string=)))))
                               (rank-now (and now (xf:conformance-rank now))) (rank-floor (xf:conformance-rank floor)))
                          (xi2-check (format nil "xsw3 ~a × ~(~a~): at its floor, ~a~@[ (~a)~]" kind target floor
                                             (cond ((null rank-now) nil)
                                                   ((< rank-now rank-floor) "BELOW: a control lost")
                                                   ((> rank-now rank-floor) "ABOVE: raise the floor in data/conformance-floor.sexp")))
                                     floor (lambda () now)))))))
  (xsw3-truth-cells))
