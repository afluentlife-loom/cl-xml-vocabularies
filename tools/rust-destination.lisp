;;;; tools/rust-destination.lisp — the Rust compiled tier measured against
;;;; its DESTINATION: every W3C XSLT 3.0 suite case, compiled and agreeing.
;;;;
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/rust-destination.lisp")' \
;;;;        --eval '(rust-destination:run)'
;;;;
;;;; Reads two per-case files, each written by its own full run:
;;;;   rust-xml-vocabularies/docs/ratchet-cases.tsv — the RUST tier's class
;;;;     for every case (rust-xml-vocabularies/tools/ratchet.sh): compiled
;;;;     (with its verdict against the engine), door (with the doors), skip
;;;;     (the harness cannot run it yet, with the reason), engine-refused,
;;;;     printer-error;
;;;;   docs/xslt30-verdicts.tsv — the ENGINE's verdict on every case against
;;;;     the suite (tools/xslt30-verdicts.sh): OK, FAIL, ERR, SKIP, and the
;;;;     two the catalog's dependencies decide — N/A (another processor's
;;;;     case) and OPT (an optional feature the engine does not claim); a
;;;;     set skipped whole is one row with CASE `*'.
;;;; and writes rust-xml-vocabularies/docs/destination.md, appending one row
;;;; per engine revision to docs/destination-history.tsv.
;;;;
;;;; TWO HORIZONS. PARITY: every case the engine passes, compiled and
;;;; agreeing — the Rust tier is measured against the engine, so this is
;;;; the destination it can reach on its own. CONFORMANCE: every case that
;;;; APPLIES (the suite less N/A and OPT), which also needs the engine's own
;;;; gaps closed. Until 2026-09-26 its denominator was the whole suite, and
;;;; 2,906 cases no processor at this engine's versions could pass read as
;;;; the engine's gap (30.3% where the applicable measure is 37.9%).
;;;;
;;;; A case the engine passes by REFUSING the stylesheet (a static error
;;;; the suite expects) counts as covered by construction: the printer
;;;; compiles through the engine's own front end, so it refuses it too.

(defpackage #:rust-destination
  (:use #:cl)
  (:export #:run))

(in-package #:rust-destination)

(defparameter *root*
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun rel (path) (merge-pathnames path *root*))

(defun read-tsv (path)
  (with-open-file (in path :external-format :utf-8)
    (loop for line = (read-line in nil)
          while line
          when (plusp (length line))
            collect (uiop:split-string line :separator '(#\Tab)))))

(defparameter *themes*
  ;; (THEME . substrings of a door's name), first match wins — so the
  ;; specific come before the general
  '(("schema-aware typing" "schema" "xsl:type" "validation" "with a type" "type NIL" "typed"
     "-Inline" "instance of my:" "import-schema")
    ("streaming" "stream" "xsl:fork" "xsl:merge" "snapshot" "copy-accumulators" "accumulator")
    ("dates, times and durations" "date" "time" "duration" "Duration" "timezone")
    ("maps and arrays" "map" "array" "`?` lookup" ":map" "square" "curly")
    ("dynamic evaluation" ":evaluate" "function-lookup" "computed name" "computed arity" "dynamic")
    ("output and serialization" "output" "encoding" "serializ" "result-document" "character-map"
     "html" "xhtml" "method" "indent" "normalization-form" "parameter-document")
    ("packages" "package" "override" "visibility" "abstract")
    ("documents and URIs" "document(" "unparsed" "collection" "uri" "doc(" "base-uri" "source-document")
    ("grouping, sorting, collations" "group" "sort" "collation" "lang")
    ("numbering and number formats" "number" "format-integer" "picture")
    ("namespaces" "namespace")
    ("function items" "function" "fn-ref" "inline" "partial")))

(defun door-theme (door)
  (or (car (find-if (lambda (row) (some (lambda (k) (search k door)) (cdr row))) *themes*))
      "other"))

(defun pct (a b) (if (zerop b) 0 (/ (round (* 1000 a) b) 10.0)))

(defun run (&key (ratchet-cases (rel "rust-xml-vocabularies/docs/ratchet-cases.tsv"))
                 (verdicts (rel "docs/xslt30-verdicts.tsv"))
                 (out (rel "rust-xml-vocabularies/docs/destination.md"))
                 (history (rel "rust-xml-vocabularies/docs/destination-history.tsv")))
  (let* ((rust (make-hash-table :test 'equal))
         (engine (make-hash-table :test 'equal))
         (keys '()))
    (dolist (r (read-tsv ratchet-cases))
      (destructuring-bind (set case class &optional (detail "")) r
        (let ((k (cons set case)))
          (push k keys)
          (setf (gethash k rust) (cons class detail)))))
    ;; a set the driver skips WHOLE is one row, CASE `*': its verdict
    ;; (N/A or OPT) is every one of its cases'
    (dolist (r (read-tsv verdicts))
      (destructuring-bind (set case verdict &optional reason) r
        (declare (ignore reason))
        (setf (gethash (cons set case) engine) verdict)))
    (setf keys (nreverse keys))
    (let* ((suite (length keys))
           (matrix (make-hash-table :test 'equal))
           (engine-ok 0) (covered-ok 0) (covered-all 0)
           ;; the cases written for this processor's required core: the
           ;; suite less N/A (another processor's) and OPT (an optional
           ;; feature the engine does not claim)
           (applicable 0)
           (skip-reasons (make-hash-table :test 'equal))
           (gap-doors '())             ; (door-list . key) for engine-OK cases behind doors
           (theme-cases (make-hash-table :test 'equal)))
      (flet ((rust-class (k)
               (destructuring-bind (class . detail) (gethash k rust)
                 (cond ((string= class "compiled")
                        (if (member detail '("SAME" "ERR-SAME") :test #'string=) "compiled, agrees" "compiled, differs"))
                       ((string= class "engine-refused") "refused statically")
                       ((string= class "door") "behind a door")
                       ((string= class "skip") "harness cannot run")
                       (t "printer error")))))
        (dolist (k keys)
          (let* ((v (or (gethash k engine) (gethash (cons (car k) "*") engine) "?"))
                 (rc (rust-class k))
                 (ok (string= v "OK"))
                 (covered (or (string= rc "compiled, agrees")
                              (and ok (string= rc "refused statically")))))
            (incf (gethash (cons v rc) matrix 0))
            (unless (member v '("N/A" "OPT") :test #'string=) (incf applicable))
            (when ok (incf engine-ok))
            (when covered (incf covered-all))
            (when (and ok covered) (incf covered-ok))
            (when ok
              (cond ((string= rc "harness cannot run")
                     (incf (gethash (cdr (gethash k rust)) skip-reasons 0)))
                    ((string= rc "behind a door")
                     (let* ((doors (mapcar (lambda (d) (string-trim " " d))
                                           (uiop:split-string (cdr (gethash k rust)) :separator "|")))
                            (themes (remove-duplicates (mapcar #'door-theme doors) :test #'string=)))
                       (push (cons doors themes) gap-doors)
                       (dolist (th themes) (incf (gethash th theme-cases 0))))))))))
      ;; the greedy roadmap: open, each round, the theme that frees the most
      ;; engine-passing door-blocked cases (every door of the case in an
      ;; opened theme)
      (let* ((all-themes (let (acc) (maphash (lambda (k v) (declare (ignore v)) (push k acc)) theme-cases) acc))
             (opened '()) (roadmap '()) (freed-so-far 0))
        (loop while (set-difference all-themes opened :test #'string=)
              do (let ((best nil) (best-n -1))
                   (dolist (th (set-difference all-themes opened :test #'string=))
                     (let ((n (count-if (lambda (g) (subsetp (cdr g) (cons th opened) :test #'string=)) gap-doors)))
                       (when (> n best-n) (setf best th best-n n))))
                   (push best opened)
                   (push (list best (- best-n freed-so-far) best-n) roadmap)
                   (setf freed-so-far best-n)))
        (setf roadmap (nreverse roadmap))
        ;; history
        (let* ((rev (string-trim '(#\Newline #\Space)
                                 (uiop:run-program (list "git" "-C" (namestring *root*) "rev-parse" "--short" "HEAD")
                                                   :output :string)))
               (row (format nil "~a	~a	~d	~d	~d	~d	~d" (multiple-value-bind (s m h day month year) (get-decoded-time) ; date +%Y-%m-%d, local (internal record of 2026-12-15)
                                                                       (declare (ignore s m h))
                                                                       (format nil "~4,'0d-~2,'0d-~2,'0d" year month day))
                            rev suite engine-ok covered-ok covered-all applicable))
               (old (and (probe-file history) (remove-if (lambda (r) (string= (second r) rev)) (read-tsv history)))))
          (with-open-file (o history :direction :output :if-exists :supersede :external-format :utf-8)
            (dolist (r old) (format o "~{~a~^	~}~%" r))
            (format o "~a~%" row))
          (with-open-file (o out :direction :output :if-exists :supersede :external-format :utf-8)
            (format o "# Destination — the Rust tier against complete coverage~%~%")
            (format o "GENERATED by the parent's `tools/rust-destination.lisp` (engine ~a); do not edit.~%~%" rev)
            (format o "The destination is every W3C XSLT 3.0 suite case compiled to Rust and agreeing. Two horizons:~%")
            (format o "**parity** — every case the ENGINE passes (the Rust tier is measured against the engine, so~%")
            (format o "this is what it can reach on its own); **conformance** — every case that applies, which also~%")
            (format o "needs the engine's own gaps closed. A case the engine passes by refusing the stylesheet (a~%")
            (format o "static error the suite expects) is covered by construction: the printer compiles through~%")
            (format o "the engine's front end.~%~%")
            (format o "Conformance counts the cases that APPLY: the suite less **N/A** — cases written for another~%")
            (format o "processor (another XSLT or Unicode version, or one without a feature this engine has) — and~%")
            (format o "**OPT** — cases wanting an optional feature the engine does not claim (the namespace axis,~%")
            (format o "disable-output-escaping, XML 1.1). The catalog's own dependencies decide both.~%~%")
            (format o "| horizon | covered | of | % |~%|---|---:|---:|---:|~%")
            (format o "| **parity** — cases the engine passes | **~d** | ~d | **~,1f%** |~%" covered-ok engine-ok (pct covered-ok engine-ok))
            (format o "| conformance — the cases that apply | ~d | ~d | ~,1f% |~%" covered-ok applicable (pct covered-ok applicable))
            (format o "| (the engine itself, against the cases that apply) | ~d | ~d | ~,1f% |~%" engine-ok applicable (pct engine-ok applicable))
            (format o "| (the whole suite, N/A and OPT included) | ~d | ~d | ~,1f% |~%~%" covered-ok suite (pct covered-ok suite))
            (format o "## Every case: the engine's verdict × the Rust tier's class~%~%")
            (let ((classes '("compiled, agrees" "compiled, differs" "refused statically" "behind a door"
                             "harness cannot run" "printer error"))
                  (verdicts '("OK" "FAIL" "ERR" "SKIP" "OPT" "N/A" "?")))
              (format o "| engine \\ Rust | ~{~a~^ | ~} | total |~%|---|~{~a~}---:|~%" classes (mapcar (constantly "---:|") classes))
              (dolist (v verdicts)
                (let ((cells (mapcar (lambda (c) (gethash (cons v c) matrix 0)) classes)))
                  (when (plusp (reduce #'+ cells))
                    (format o "| ~a | ~{~d~^ | ~} | ~d |~%"
                            (cond ((string= v "?") "no verdict")
                                  ((string= v "N/A") "N/A — another processor's")
                                  ((string= v "OPT") "OPT — an optional feature not claimed")
                                  ((string= v "SKIP") "SKIP — applies, not run (xsl:merge, the driver)")
                                  (t v))
                            cells (reduce #'+ cells))))))
            (format o "~%## The gap to parity: ~d engine-passing cases not yet covered~%~%" (- engine-ok covered-ok))
            (format o "### Cases the ratchet's harness cannot run yet (a harness gap, not a printer one)~%~%| reason | cases |~%|---|---:|~%")
            (let (rows) (maphash (lambda (k v) (push (cons k v) rows)) skip-reasons)
              (dolist (r (sort rows #'> :key #'cdr)) (format o "| ~a | ~d |~%" (car r) (cdr r))))
            (format o "~%### Cases behind printer doors, by theme~%~%A case counts under every theme one of its doors belongs to.~%~%| theme | cases |~%|---|---:|~%")
            (let (rows) (maphash (lambda (k v) (push (cons k v) rows)) theme-cases)
              (dolist (r (sort rows #'> :key #'cdr)) (format o "| ~a | ~d |~%" (car r) (cdr r))))
            (format o "~%### A roadmap: themes in the order that frees the most engine-passing cases~%~%")
            (format o "A case is freed when EVERY one of its doors is in an opened theme. The door-blocked cases~%")
            (format o "only; the harness gap above is separate.~%~%| step | theme | frees | cumulative | parity then |~%|---:|---|---:|---:|---:|~%")
            (loop for (th n cum) in roadmap for i from 1
                  do (format o "| ~d | ~a | ~d | ~d | ~,1f% |~%" i th n cum (pct (+ covered-ok cum) engine-ok)))
            (format o "~%### The largest doors among the engine-passing cases~%~%| door | theme | cases | only door |~%|---|---|---:|---:|~%")
            (let ((n (make-hash-table :test 'equal)) (sole (make-hash-table :test 'equal)) rows)
              (dolist (g gap-doors)
                (dolist (d (remove-duplicates (car g) :test #'string=)) (incf (gethash d n 0)))
                (when (= 1 (length (remove-duplicates (car g) :test #'string=))) (incf (gethash (first (car g)) sole 0))))
              (maphash (lambda (k v) (push (list k v (gethash k sole 0)) rows)) n)
              (loop for (d c s) in (sort rows #'> :key #'second) repeat 30
                    do (format o "| ~a | ~a | ~d | ~d |~%" (substitute #\/ #\| d) (door-theme d) c s)))
            (format o "~%## History~%~%| date | engine | applicable | engine passes | parity covered | parity % | conformance % |~%|---|---|---:|---:|---:|---:|---:|~%")
            ;; a row written before N/A and OPT were split carries no
            ;; APPLICABLE; the verdicts it was measured on are the same
            ;; survey's, so today's count stands in for it
            (dolist (r (read-tsv history))
              (destructuring-bind (date rev suite ok cov all &optional app) r
                (declare (ignore suite all))
                (let ((app (if app (parse-integer app) applicable)))
                  (format o "| ~a | ~a | ~d | ~a | ~a | ~,1f% | ~,1f% |~%" date rev app ok cov
                          (pct (parse-integer cov) (parse-integer ok))
                          (pct (parse-integer cov) app))))))
          (format t "~&rust-destination: parity ~d/~d (~,1f%), conformance ~d/~d (~,1f%), engine ~d/~d (~,1f%), suite ~d~%"
                  covered-ok engine-ok (pct covered-ok engine-ok) covered-ok applicable (pct covered-ok applicable)
                  engine-ok applicable (pct engine-ok applicable) suite)
          (list :parity (list covered-ok engine-ok) :applicable applicable :suite suite :roadmap roadmap))))))
