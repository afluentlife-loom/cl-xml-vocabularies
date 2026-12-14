;;;; tools/rust-stylesheet-ratchet.lisp — the compiled tier against the
;;;; engine over the W3C XSLT 3.0 suite: every test case whose stylesheet
;;;; the Rust printer compiles with zero doors, as one module of one
;;;; generated crate, with the ENGINE's answer for the same case as the
;;;; oracle.
;;;;
;;;; Usage (cold image, FROM THE PROJECT ROOT):
;;;;   sbcl --dynamic-space-size 3072 --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/rust-stylesheet-ratchet.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/rust-ratchet:emit "/tmp/ratchet")'
;;;;   ;; then rust-xml-vocabularies/tools/ratchet.sh builds the crate once,
;;;;   ;; runs every case, compares, and books the tally per set.
;;;;
;;;; WHAT A CASE IS HERE. The catalog's <test-case>, read with the xslt30
;;;; driver's own helpers: its stylesheet (the <test><stylesheet file=…>
;;;; or the environment's), its source (the environment's role="."
;;;; <source file=…>; an inline <content> is written out), and nothing
;;;; else — a case with parameters, an initial template / mode /
;;;; function / match selection, a streamed source, or more than one
;;;; stylesheet is SKIPPED with the reason booked, not approximated.
;;;;
;;;; THE ORACLE is the engine's own `transform' on the same stylesheet
;;;; and source, serialized with the stylesheet's output declaration (the
;;;; method declared, so an xhtml root does not switch methods). Where
;;;; the engine raises, the case expects an ERROR, and the compiled
;;;; stylesheet must raise too (any code: the compiled tier's codes are
;;;; compared later). The suite's own assertions are NOT the oracle —
;;;; the claim under test is "identical to the engine".
;;;;
;;;; OUTPUT. In the rust-xml-vocabularies checkout (RUST_XML_VOCABULARIES,
;;;; or one nested in or beside this tree), GENERATED whole, committed
;;;; there (internal record of 2026-10-30): *SHARD-COUNT* shard crates
;;;; crates/stylesheets/xslt30-NN/ (Cargo.toml, src/lib.rs with one `pub
;;;; mod` per case of its test sets and a CASES registry, tests/registry.rs);
;;;; the umbrella crate crates/stylesheets/xslt30/ (*CRATE-ROOT*: their
;;;; registries joined, examples/run.rs the runner); docs/aot-shards.tsv,
;;;; the set → shard table, read back so a set keeps its shard; and the
;;;; shards' block of the workspace Cargo.toml (debuginfo off). One crate of
;;;; every case was one rustc of ~20 GB; cargo runs one rustc per shard per
;;;; job, so a shard is a sixty-fourth, a set larger than *PART-CHARS* in
;;;; parts. And,
;;;; in OUT-DIR: manifest.tsv (case, set, module, source path, expected
;;;; status, and `inline' / `file' — an inline source has no base URI, on
;;;; either side) and expected/<module>.xml (the engine's text).

(unless (find-package "CL-XML-VOCABULARIES/TEST")
  (asdf:load-system "cl-xml-vocabularies/test"))
(unless (find-package "CL-XML-VOCABULARIES/RUST-STYLESHEET")
  (load (merge-pathnames "tools/compile-stylesheet-rust.lisp"
                         (asdf:system-source-directory "cl-xml-vocabularies"))))

(defpackage #:cl-xml-vocabularies/rust-ratchet
  (:nicknames #:rust-ratchet)
  (:use #:cl)
  (:export #:emit #:*crate-root*))

(in-package #:cl-xml-vocabularies/rust-ratchet)

(defparameter *crate-root* nil
  "The crate EMIT writes. NIL: crates/stylesheets/xslt30/ in the
   rust-xml-vocabularies checkout the printer's RUST-TREE discovers
   (RUST_XML_VOCABULARIES, or one nested in or beside this tree) — the
   nested layout is no longer assumed (Rust plan-0040 R4, internal record of 2026-10-29 S6).")

(defun crate-root ()
  "*CRATE-ROOT*, or crates/stylesheets/xslt30/ of the discovered checkout."
  (or *crate-root*
      (merge-pathnames "crates/stylesheets/xslt30/" (cl-xml-vocabularies/rust-stylesheet:rust-tree))))

(defparameter *per-case-seconds* 20
  "The PRINTER's limit per case: compiling a stylesheet to Rust. It also
   bounds the printer's memory — the DocBook stylesheets (docbook-002,
   694 named templates) print for longer than this, and given 60 s one
   exhausted a 3 GB heap (step 47). See *ENGINE-SECONDS* for the engine's
   answer, which has its own limit.")

(defparameter *engine-seconds* 60
  "The ENGINE's limit for its answer to one case, the same as the
   compiled side's (ratchet.sh's RATCHET_CASE_SECONDS). It shared the
   printer's 20 s until step 47, and si-try-119 — round(avg()) over the
   5 MB big-transactions.xml, 15.6 s measured alone — timed out on this
   side only, booking an ERR-DIFF the compiled tier had not earned.")

;;; The driver's helpers, by name (its package is not :use'd, to keep the
;;; dependency visible).
(defun t-sym (name) (find-symbol name "CL-XML-VOCABULARIES/TEST"))
(defun attr (elem name) (funcall (t-sym "ATTR") elem name))
(defun find-children (elem name) (funcall (t-sym "FIND-CHILDREN") elem name))
(defun find-first-child (elem name) (funcall (t-sym "FIND-FIRST-CHILD") elem name))
(defun parse-catalog () (funcall (t-sym "PARSE-CATALOG")))
(defun parse-xml-file (path) (funcall (t-sym "PARSE-XML-FILE") path))
(defun find-env-by-name (root name) (funcall (t-sym "FIND-ENV-BY-NAME") root name))

(defun xslt30-root ()
  "The W3C XSLT 3.0 suite's directory as the xslt30 driver discovered it
   (*XSLT30-ROOT*: the corpus cache, wherever this host keeps it): the
   root every path a module names is printed under (the printer's
   *CORPUS-ROOT*), and the root ratchet.sh hands the runner
   (XDM_CORPUS_ROOT, read from OUT-DIR/corpus-root)."
  (symbol-value (t-sym "*XSLT30-ROOT*")))

(defun module-name (set-name case-name)
  (format nil "c_~a__~a"
          (cl-xml-vocabularies/rust-stylesheet::rust-ident set-name)
          (cl-xml-vocabularies/rust-stylesheet::rust-ident case-name)))

(defun case-shape (ts-root tc ts-dir out-dir)
  "(values STYLESHEET-PATH SOURCE-PATH INITIAL-TEMPLATE INLINE-P) for a case this
   ratchet runs — INITIAL-TEMPLATE the catalog's name, or NIL — or
   (values NIL REASON) for one it skips."
  (let* ((test (find-first-child tc "test"))
         (env-ref (let ((e (find-first-child tc "environment"))) (and e (attr e "ref"))))
         (env-elem (or (and env-ref (find-env-by-name ts-root env-ref))
                       (find-first-child tc "environment")))
         (stylesheets (and test (find-children test "stylesheet")))
         (env-stylesheet (and env-elem (find-first-child env-elem "stylesheet")))
         (source (and env-elem (find-first-child env-elem "source"))))
    (cond
      ((null test) (values nil "no <test>"))
      ((find-children test "param") (values nil "parameters"))
      ((find-first-child test "initial-mode") (values nil "initial-mode"))
      ;; The two spellings the catalog uses (measured 2026-09-17: 6,287
      ;; unprefixed, 32 `xsl:initial-template'); any other is booked.
      ((let ((it (find-first-child test "initial-template")))
         (and it (position #\: (attr it "name"))
              (not (equal (attr it "name") "xsl:initial-template"))))
       (values nil "initial-template with another prefix"))
      ;; Call-template invocation with NO source: the focus is absent
      ;; (§2.3.4). SOURCE-PATH is NIL; the manifest spells it `-'.
      ((and (find-first-child test "initial-template") (null source))
       (let* ((ss (if stylesheets (attr (first stylesheets) "file")
                      (and env-stylesheet (attr env-stylesheet "file"))))
              (ss-path (and ss (merge-pathnames ss ts-dir))))
         (cond ((null ss-path) (values nil "no stylesheet"))
               ((not (probe-file ss-path)) (values nil "stylesheet file missing"))
               (t (values ss-path nil (attr (find-first-child test "initial-template") "name"))))))
      ((find-first-child test "initial-function") (values nil "initial-function"))
      ((find-first-child test "initial-match-selection") (values nil "initial-match-selection"))
      ((find-first-child test "package") (values nil "packages"))
      ((> (length stylesheets) 1) (values nil "several stylesheets"))
      ((and (null stylesheets) (null env-stylesheet)) (values nil "no stylesheet"))
      ((null source) (values nil "no source"))
      ((not (equal (attr source "role") ".")) (values nil "source role is not ."))
      ((attr source "select") (values nil "source select"))
      ((equal (attr source "streamable") "true") (values nil "streamed source"))
      ((member (attr source "validation") '("strict" "lax") :test #'equal) (values nil "validated source"))
      (t
       (let* ((ss (if stylesheets (attr (first stylesheets) "file") (attr env-stylesheet "file")))
              (ss-path (merge-pathnames ss ts-dir))
              (content (find-first-child source "content"))
              (src-path (cond ((attr source "file") (merge-pathnames (attr source "file") ts-dir))
                              (content
                               (let ((p (merge-pathnames (format nil "inline/~a.xml" (attr tc "name")) out-dir)))
                                 (ensure-directories-exist p)
                                 (with-open-file (o p :direction :output :if-exists :supersede :external-format :utf-8)
                                   (write-string (cl-xml-vocabularies/dom:string-value content) o))
                                 p))
                              (t nil))))
         (cond ((null src-path) (values nil "source without file or content"))
               ((not (probe-file ss-path)) (values nil "stylesheet file missing"))
               ((not (probe-file src-path)) (values nil "source file missing"))
               (t (values ss-path src-path
                          (let ((it (find-first-child test "initial-template")))
                            (and it (attr it "name")))
                          ;; INLINE-P: the source was <content>, written to a
                          ;; scratch file only so the runner has a path; it
                          ;; has NO base URI, as the xslt30 driver parses it.
                          (and content t)))))))))

(defun render-module (compiled name &optional base path)
  "The module text for COMPILED, or (values NIL DOORS). BASE is the
   stylesheet's own directory, which a constant xsl:source-document href
   resolves against (the base URI is a compile-time fact)."
  (let ((doors '()))
    (let ((text (handler-bind ((cl-xml-vocabularies/rust-stylesheet:unsupported
                                 (lambda (c)
                                   (push (cl-xml-vocabularies/rust-stylesheet::unsupported-what c) doors)
                                   (invoke-restart 'cl-xml-vocabularies/rust-stylesheet::placeholder))))
                  (with-output-to-string (cl-xml-vocabularies/rust-stylesheet::*out*)
                    (let ((cl-xml-vocabularies/rust-stylesheet::*indent* 1)
                          ;; every path printed under the suite's root, which
                          ;; the runner is told at run time (internal record of 2026-10-29 S5)
                          (cl-xml-vocabularies/rust-stylesheet::*corpus-root* (xslt30-root))
                          (cl-xml-vocabularies/rust-stylesheet::*stylesheet-base* base)
                          ;; fn:document('') reads the stylesheet's own file
                          (cl-xml-vocabularies/rust-stylesheet::*stylesheet-path* path))
                      (cl-xml-vocabularies/rust-stylesheet::emit-lib compiled name))))))
      (if doors (values nil (remove-duplicates doors :test #'equal)) (values text nil)))))

(defparameter *ratchet-now* "2026-01-01T12:34:56Z"
  "The current instant both sides of the ratchet see: the engine through
   FN::*FIXED-CURRENT-DATETIME*, the compiled crate through the
   XDM_CURRENT_DATETIME variable ratchet.sh exports — so a case printing
   current-date() compares equal rather than by the clock (step 46).")

(defun ratchet-now ()
  "*RATCHET-NOW* as the engine's xs:dateTime value."
  (cl-xml-vocabularies/datetime::%make-datetime
   :year 2026 :month 1 :day 1 :hours 12 :minutes 34 :seconds 56 :timezone 0))

(defun engine-answer (ss-doc src-doc compiled &optional initial-template)
  "(values STATUS TEXT): :ok and the serialized result, or :error and the
   condition's text. INITIAL-TEMPLATE is passed to `transform' as the
   xslt30 driver passes it — the catalog's name, unresolved. The result is
   serialized with COMPILED's output definition AND COMPILED, which its
   character maps are resolved against (internal record of 2026-10-29 S2)."
  (handler-case
      (sb-ext:with-timeout *engine-seconds*
        (let* ((spec (or (slot-value compiled 'cl-xml-vocabularies/xslt::output-spec)
                         (cl-xml-vocabularies/xslt::make-xslt-output-spec)))
               (spec (let ((s (cl-xml-vocabularies/xslt::copy-xslt-output-spec spec)))
                       (setf (cl-xml-vocabularies/xslt::xslt-output-spec-method-declared s) t)
                       s))
               (result (let ((cl-xml-vocabularies/fn::*fixed-current-datetime* (ratchet-now)))
                         (cl-xml-vocabularies/xslt::transform ss-doc src-doc
                                                              :initial-template initial-template))))
          ;; COMPILED is passed as fn:transform passes it (fn-transform.lisp):
          ;; the output definition holds its use-character-maps as NAMES,
          ;; resolved against the stylesheet (RESOLVE-CHARACTER-MAPS) — the
          ;; copy above keeps the names, and a top-level stylesheet's spec has
          ;; no owner to resolve them, so without it character-map-001 and its
          ;; siblings answered unmapped (internal record of 2026-10-29 S2)
          (values :ok (if (stringp result) result
                          (cl-xml-vocabularies/xslt::serialize-result result spec compiled)))))
    (sb-ext:timeout () (values :error "timeout"))
    (error (e) (values :error (substitute #\Space #\Newline (princ-to-string e))))))

(defun entry-function (initial-template with-source-p)
  "The case's entry point when the catalog names an initial template: the
   module's `call_template' with the name resolved as `transform' resolves
   the catalog's two spellings — `xsl:initial-template' to the XSLT
   namespace, an unprefixed name to no namespace (xslt.lisp, the
   INITIAL-TEMPLATE binding in TRANSFORM) — and the source's root as the
   focus, or an absent focus when the case supplies no source (the runner
   is then handed `-' and an empty stand-in document the entry ignores)."
  (format nil "~%    /// The catalog's invocation: call-template ~a~:[ with no source~;~].~%    pub fn entry<'d>(doc: &'d Document, out: &mut Builder, ser: &mut SerializationParams) -> XdmResult<()> {~%        xdm::rt::generate_id_reset();~%        xdm::rt::current_datetime_reset();~%        call_template(~a, ~:[None~;Some(doc)~], out, ser)~%    }~%"
          initial-template with-source-p
          (cl-xml-vocabularies/rust-stylesheet::rs
           (if (equal initial-template "xsl:initial-template")
               (format nil "Q{~a}initial-template" cl-xml-vocabularies/xslt::+xsl-namespace+)
               (format nil "Q{}~a" initial-template)))
          with-source-p))

(defparameter *shard-count* 64
  "How many crates the compiled cases are split into (internal record of 2026-10-30). One
   crate of 4,592 modules was one rustc of ~11 GB in its front end and ~20
   GB in code generation (22 GB tree peak on the Apple M4 Max machine; a 15 GB host could not
   build it). Split, cargo runs one rustc per shard per job, so the tree's
   peak is the job count times a shard's rustc: measured at 16 jobs with
   whole sets, 15.9 GB at 16 shards, 8.5 GB at 32, 8.7 GB at 64, and 7.3
   to 9.7 GB at 32 with debuginfo off — the seven largest sets (2.3 to 3.5
   MB of Rust each) bound it whatever N; with sets over *PART-CHARS* split
   into parts, 5.1 to 5.5 GB at 64, 4.1 to 4.3 GB at 96, in the same wall
   time (internal record of 2026-10-30 S1, S3).")

(defparameter *part-chars* 1000000
  "A test set with more Rust than this (in characters) is split into PARTS,
   SET/1 … SET/P, P = ceiling(chars / this) when the set is first placed,
   so no shard holds more than about a sixty-fourth of the cases: whole,
   si-attribute's 3.5 MB was one rustc of ~0.9 GB beside fifteen others.
   A part is placed like a set (ASSIGN-SHARDS); a module's part is a hash
   of its name (MODULE-UNIT), so it does not move when its set changes.")

(defun stable-hash (string)
  "FNV-1a (32 bits) of STRING's characters: the same on every image and
   host, unlike SXHASH."
  (let ((h 2166136261))
    (loop for c across string
          do (setf h (logand #xFFFFFFFF (* (logxor h (char-code c)) 16777619))))
    h))

(defun set-parts (set chars recorded)
  "How many parts SET (CHARS of Rust this emit) is written in. RECORDED
   decides when it can: the number of its SET/K rows, or 1 for a row of the
   whole set — a recorded placement is kept, not re-cut, so its modules do
   not move. A set new to the table: ceiling(CHARS / *PART-CHARS*)."
  (let ((prefix (format nil "~a/" set)))
    (let ((k (count-if (lambda (r) (and (> (length (first r)) (length prefix))
                                        (string= prefix (first r) :end2 (length prefix))))
                       recorded)))
      (cond ((plusp k) k)
            ((assoc set recorded :test #'string=) 1)
            (t (max 1 (ceiling chars *part-chars*)))))))

(defun module-unit (name set parts)
  "The unit the shard table places module NAME of SET in: the set itself,
   or, when the set is written in PARTS > 1, the part SET/K with K one plus
   NAME's STABLE-HASH modulo PARTS."
  (if (<= parts 1)
      set
      (format nil "~a/~d" set (1+ (mod (stable-hash name) parts)))))

(defun sibling-dir (name)
  "The directory NAME beside *CRATE-ROOT* (crates/stylesheets/NAME/)."
  (make-pathname :directory (append (butlast (pathname-directory *crate-root*)) (list name))
                 :name nil :type nil :defaults *crate-root*))

(defun rust-root ()
  "The Rust checkout *CRATE-ROOT* belongs to: three directories above it."
  (make-pathname :directory (butlast (pathname-directory *crate-root*) 3)
                 :name nil :type nil :defaults *crate-root*))

(defun shard-name (k)
  "Shard K's directory name (1-based): xslt30-01 … xslt30-32."
  (format nil "xslt30-~2,'0d" k))

(defun write-file-text (path text)
  "Write TEXT to PATH (UTF-8), its directories made."
  (ensure-directories-exist path)
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text o))
  path)

(defun read-shard-table (path)
  "The recorded set → shard table at PATH (docs/aot-shards.tsv) as a list
   of (SET SHARD MODULES CHARS), or NIL when there is none."
  (when (probe-file path)
    (with-open-file (in path :external-format :utf-8)
      (loop for line = (read-line in nil) while line
            unless (or (zerop (length line)) (char= (char line 0) #\#))
              collect (destructuring-bind (set shard modules chars)
                          (uiop:split-string line :separator '(#\Tab))
                        (list set (parse-integer shard) (parse-integer modules) (parse-integer chars)))))))

(defun assign-shards (sizes recorded n &key carry)
  "Each set's shard, 1 to N, as an EQUAL hash table. SIZES: (SET . CHARS)
   for this emit's sets; RECORDED: the table's rows (READ-SHARD-TABLE).
   STABLE: a set with a row keeps its shard, whatever else changed; a set
   new to the table goes, largest first (ties by name), to the lightest
   shard (ties to the lowest number) — so the first emit packs by size and
   a later one moves nothing it has placed. CARRY (a set-restricted emit):
   the recorded sets this emit did not print still weigh on their shards."
  (let ((shard (make-hash-table :test 'equal))
        (load (make-array (1+ n) :initial-element 0))
        (new '()))
    (when carry
      (dolist (r recorded)
        (when (and (<= 1 (second r) n) (not (assoc (first r) sizes :test #'string=)))
          (incf (aref load (second r)) (fourth r)))))
    (dolist (s sizes)
      (let ((row (assoc (car s) recorded :test #'string=)))
        (if (and row (<= 1 (second row) n))
            (progn (setf (gethash (car s) shard) (second row))
                   (incf (aref load (second row)) (cdr s)))
            (push s new))))
    (dolist (s (sort new (lambda (a b) (or (> (cdr a) (cdr b))
                                           (and (= (cdr a) (cdr b)) (string< (car a) (car b)))))))
      (let ((k (loop with best = 1 for k from 2 to n
                     when (< (aref load k) (aref load best)) do (setf best k)
                     finally (return best))))
        (setf (gethash (car s) shard) k)
        (incf (aref load k) (cdr s))))
    shard))

(defun write-shard-table (path rows)
  "Write ROWS, (SET SHARD MODULES CHARS), to PATH as docs/aot-shards.tsv,
   by shard then set."
  (write-file-text
   path
   (with-output-to-string (s)
     (format s "# docs/aot-shards.tsv — GENERATED by cl tools/rust-stylesheet-ratchet.lisp EMIT (cl internal record of 2026-10-30); not edited by hand.~%")
     (format s "# The crate each W3C XSLT 3.0 test set's compiled cases live in: crates/stylesheets/xslt30-SHARD.~%")
     (format s "# A set of more than ~:d characters of Rust is written in parts SET/K, a module's part a hash~%" *part-chars*)
     (format s "# of its name. READ BACK by every emit: a unit (set or part) keeps its shard, a set keeps its~%")
     (format s "# parts; a unit new to the table goes, largest first, to the lightest shard. Delete the file~%")
     (format s "# to re-cut and re-pack every set by size.~%")
     (format s "# unit	shard	modules	chars (of Rust, the unit's modules)~%")
     (dolist (r (sort (copy-list rows) (lambda (a b) (or (< (second a) (second b))
                                                          (and (= (second a) (second b)) (string< (first a) (first b)))))))
       (format s "~{~a~^	~}~%" r)))))

(defun shard-manifest (k prefix)
  "Shard K's Cargo.toml: its kernel dependencies the workspace's crates
   under PREFIX (CRATE-PREFIX; cl internal record of 2026-11-29), by their unprefixed keys, so
   the shard's src/lib.rs (a frozen input) names them alike under any
   prefix; never published (publish = false)."
  (flet ((dep (key) (cl-xml-vocabularies/rust-stylesheet:kernel-dependency key (format nil "../../~a" key) prefix)))
    (format nil "# GENERATED by tools/rust-stylesheet-ratchet.lisp — do not edit.~%[package]~%name = \"xslt30-stylesheets-~2,'0d\"~%description = \"Shard ~2,'0d of the W3C XSLT 3.0 suite cases the Rust printer compiles with zero doors: the test sets docs/aot-shards.tsv assigns it, one module each.\"~%version.workspace = true~%edition.workspace = true~%license.workspace = true~%authors.workspace = true~%publish = false~%~%[lib]~%# no unit tests: the library is compiled once, for tests/ and the runner (cl internal record of 2026-10-30 S1)~%test = false~%doctest = false~%~%[dependencies]~%~a~%~a~%~a~%"
            k k (dep "xdm") (dep "xdm-generated") (dep "xslt-runner"))))

(defun write-shard (k sets modules total-cases)
  "Write shard K, crates/stylesheets/xslt30-KK/: its Cargo.toml, src/lib.rs
   (MODULES, each (NAME TEXT ENTRY-P SET), and their registry CASES) and
   tests/registry.rs, which holds the registry to SETS. The library has no
   unit tests (test = false), so cargo compiles it once, for the test and
   the umbrella's runner: building a lib-test beside it doubled the front
   end's memory (internal record of 2026-10-30 S1)."
  (let* ((dir (sibling-dir (shard-name k)))
         (nn (format nil "~2,'0d" k))
         ;; a unit is a set or a part SET/K of one: the module prefix is the set's
         (prefixes (remove-duplicates
                    (mapcar (lambda (s) (format nil "c_~a" (cl-xml-vocabularies/rust-stylesheet::rust-ident
                                                            (subseq s 0 (position #\/ s)))))
                            sets)
                    :test #'string= :from-end t)))
    (write-file-text
     (merge-pathnames "Cargo.toml" dir)
     (shard-manifest k (cl-xml-vocabularies/rust-stylesheet:crate-prefix dir)))
    (write-file-text
     (merge-pathnames "src/lib.rs" dir)
     (with-output-to-string (s)
       (format s "// GENERATED by tools/rust-stylesheet-ratchet.lisp — do not edit.~%")
       (format s "//! Shard ~a of the W3C XSLT 3.0 suite cases the Rust printer compiles with zero doors~%" nn)
       (format s "//! (~d of ~d cases at engine ~a), one module each, and their registry.~%"
               (length modules) total-cases cl-xml-vocabularies/rust-stylesheet::*engine-revision*)
       (format s "//! The cases are split into ~d crates by test set (crates/stylesheets/xslt30-NN,~%" *shard-count*)
       (format s "//! docs/aot-shards.tsv; SET/K is part K of a set split by size); this one~%")
       (format s "//! holds ~:[no set~;~:*~{~a~^, ~}~].~%" sets)
       (format s "#![allow(clippy::all, non_snake_case)]~%~%")
       (format s "use xdm::serialize::SerializationParams;~%use xslt_runner::Case;~%~%")
       (dolist (m modules)
         (format s "pub mod ~a {~%~a}~%~%" (first m) (second m)))
       (format s "/// Every compiled case: (name, transform, output parameters).~%")
       (format s "pub const CASES: &[Case] = &[~%")
       (dolist (m modules)
         (format s "    (~s, ~a::~:[transform~;entry~], ~a::OUTPUT),~%"
                 (first m) (first m) (third m) (first m)))
       (format s "];~%~%#[allow(dead_code)]~%const _: Option<SerializationParams> = None;~%")))
    (write-file-text
     (merge-pathnames "tests/registry.rs" dir)
     (with-output-to-string (s)
       (format s "// GENERATED by tools/rust-stylesheet-ratchet.lisp — do not edit.~%")
       (format s "//! Shard ~a's registry: every module once, and each in a test set~%" nn)
       (format s "//! docs/aot-shards.tsv assigns this shard. The cases' answers are~%")
       (format s "//! judged by tools/ratchet.sh against the engine's, not here.~%~%")
       (format s "/// The module-name prefixes of this shard's sets.~%")
       (format s "const SETS: &[&str] = &[~{~s~^, ~}];~%~%" prefixes)
       (format s "#[test]~%fn registry() {~%")
       (format s "    let cases = xslt30_stylesheets_~a::CASES;~%" nn)
       (format s "    assert_eq!(cases.len(), ~d);~%" (length modules))
       (format s "    let mut names: Vec<&str> = cases.iter().map(|c| c.0).collect();~%")
       (format s "    names.sort();~%    names.dedup();~%")
       (format s "    assert_eq!(names.len(), cases.len(), \"a case registered twice\");~%")
       (format s "    for (name, _, _) in cases {~%")
       (format s "        assert!(SETS.iter().any(|s| name.starts_with(&format!(\"{s}__\"))), \"{name} is not in a set of this shard\");~%")
       (format s "    }~%}~%")))
    dir))

(defun umbrella-manifest (n prefix)
  "The umbrella crate's Cargo.toml over N shards: xslt-runner the
   workspace's crate under PREFIX (CRATE-PREFIX; cl internal record of 2026-11-29), the shards
   by their own names; never published (publish = false)."
  (format nil "# GENERATED by tools/rust-stylesheet-ratchet.lisp — do not edit.~%[package]~%name = \"xslt30-stylesheets\"~%description = \"Every W3C XSLT 3.0 suite case the Rust printer compiles with zero doors: the registries of the shard crates xslt30-stylesheets-NN joined, and the ratchet's runner.\"~%version.workspace = true~%edition.workspace = true~%license.workspace = true~%authors.workspace = true~%publish = false~%~%[lib]~%test = false~%doctest = false~%~%[dependencies]~%~a~%~{xslt30-stylesheets-~a = { path = \"../xslt30-~:*~a\" }~%~}"
          (cl-xml-vocabularies/rust-stylesheet:kernel-dependency "xslt-runner" "../../xslt-runner" prefix)
          (loop for k from 1 to n collect (format nil "~2,'0d" k))))

(defun write-umbrella (n modules total-cases)
  "Write the umbrella crate *CRATE-ROOT* (xslt30-stylesheets): no module of
   its own, the N shards' registries joined (SHARDS, cases()), and the
   ratchet's runner examples/run.rs over them. MODULES is the count."
  (let ((nns (loop for k from 1 to n collect (format nil "~2,'0d" k))))
    (write-file-text
     (merge-pathnames "Cargo.toml" *crate-root*)
     (umbrella-manifest n (cl-xml-vocabularies/rust-stylesheet:crate-prefix *crate-root*)))
    (write-file-text
     (merge-pathnames "src/lib.rs" *crate-root*)
     (with-output-to-string (s)
       (format s "// GENERATED by tools/rust-stylesheet-ratchet.lisp — do not edit.~%")
       (format s "//! The W3C XSLT 3.0 suite cases the Rust printer compiles with zero doors~%")
       (format s "//! (~d of ~d cases at engine ~a), in ~d shard crates by test set~%"
               modules total-cases cl-xml-vocabularies/rust-stylesheet::*engine-revision* n)
       (format s "//! (crates/stylesheets/xslt30-NN; docs/aot-shards.tsv names each set's): their~%")
       (format s "//! registries joined. One crate of every module was one rustc of ~~20 GB;~%")
       (format s "//! a shard is one of under 1 GB (cl internal record of 2026-10-30).~%~%")
       (format s "use xslt_runner::Case;~%~%")
       (format s "/// Every shard's registry, in shard order.~%")
       (format s "pub const SHARDS: &[&[Case]] = &[~%~{    xslt30_stylesheets_~a::CASES,~%~}];~%~%" nns)
       (format s "/// Every compiled case: (name, transform, output parameters).~%")
       (format s "pub fn cases() -> Vec<Case> {~%    SHARDS.iter().flat_map(|s| s.iter().copied()).collect()~%}~%")))
    (write-file-text
     (merge-pathnames "examples/run.rs" *crate-root*)
     (format nil "// GENERATED by tools/rust-stylesheet-ratchet.lisp — do not edit.~%//! `cargo run -q -p xslt30-stylesheets --example run -- CASE SOURCE.xml`~%fn main() -> std::process::ExitCode {~%    xslt_runner::main_for_cases(&xslt30_stylesheets::cases())~%}~%"))))

(defun write-workspace-profile (n)
  "Rewrite the block of the Rust workspace's Cargo.toml between its BEGIN and
   END xslt30-shards lines (appended when absent): the N shards built
   without debuginfo. A profile override names one package and lives only
   in the workspace root, so the emitter owns that block and nothing else
   of the file. Measured at 32 shards and 16 jobs: 7.3 to 7.7 GB tree peak
   against 8.5 GB with debuginfo (internal record of 2026-10-30 S1)."
  (let* ((path (merge-pathnames "Cargo.toml" (rust-root)))
         (begin "# BEGIN xslt30 shards — GENERATED by cl tools/rust-stylesheet-ratchet.lisp (internal record of 2026-10-30); do not edit")
         (end "# END xslt30 shards")
         (text (uiop:read-file-string path :external-format :utf-8))
         (block (with-output-to-string (s)
                  (format s "~a~%# The shard crates without debuginfo, which takes ~~10% off each shard's rustc~%" begin)
                  (format s "# (cl internal record of 2026-10-30 S1: 7.3-7.7 GB against 8.5 GB at 32 shards and 16 jobs).~%")
                  (loop for k from 1 to n
                        do (format s "[profile.dev.package.xslt30-stylesheets-~2,'0d]~%debug = false~%" k))
                  (format s "~a~%" end)))
         (b (search begin text))
         (e (and b (search end text :start2 b))))
    (write-file-text
     path
     (if (and b e)
         (concatenate 'string (subseq text 0 b) block
                      (subseq text (min (length text) (1+ (+ e (length end))))))
         (format nil "~a~%~%~a" (string-right-trim '(#\Newline) text) block)))))

(defun write-manifests (&key (n *shard-count*))
  "Regenerate the generated crates' MANIFESTS alone — the N shards' and the
   umbrella's Cargo.toml (SHARD-MANIFEST, UMBRELLA-MANIFEST) and the
   catalog crate's Cargo.toml and runner (WRITE-STYLESHEET-MANIFESTS) — in
   the discovered checkout, under its prefix setting (CRATE-PREFIX), every
   module (src/lib.rs, a frozen input) and test untouched: a rename of the
   kernel's crates is the setting and this call (cl internal record of 2026-11-29). Answers the
   paths written."
  (let ((*crate-root* (crate-root))
        (written '()))
    (loop for k from 1 to n
          for dir = (sibling-dir (shard-name k))
          for path = (merge-pathnames "Cargo.toml" dir)
          do (write-file-text path (shard-manifest k (cl-xml-vocabularies/rust-stylesheet:crate-prefix dir)))
             (push path written))
    (let ((path (merge-pathnames "Cargo.toml" *crate-root*)))
      (write-file-text path (umbrella-manifest n (cl-xml-vocabularies/rust-stylesheet:crate-prefix *crate-root*)))
      (push path written))
    (let ((catalog (sibling-dir "catalog")))
      (cl-xml-vocabularies/rust-stylesheet:write-stylesheet-manifests "catalog" catalog)
      (push (merge-pathnames "Cargo.toml" catalog) written)
      (push (merge-pathnames "examples/run.rs" catalog) written))
    (nreverse written)))

(defun write-crates (modules total-cases full-p)
  "The crates for MODULES, each (NAME TEXT ENTRY-P SET), in catalog order:
   *SHARD-COUNT* shards of units — a set, or a part of one larger than
   *PART-CHARS* (SET-PARTS, MODULE-UNIT) — placed by the recorded table
   (ASSIGN-SHARDS); the umbrella; the table back (rows of units this emit
   did not print kept unless FULL-P, an emit over every set); and the
   workspace's profile block. A shard directory past the count that this
   emitter wrote is removed. Returns the shard table's rows."
  (let* ((table-path (merge-pathnames "docs/aot-shards.tsv" (rust-root)))
         (recorded (read-shard-table table-path))
         (set-chars '())
         (parts (make-hash-table :test 'equal))
         (unit-of (make-hash-table :test 'equal))
         (sizes '()))
    (dolist (m modules)
      (let ((cell (assoc (fourth m) set-chars :test #'string=)))
        (if cell
            (incf (cdr cell) (length (second m)))
            (push (cons (fourth m) (length (second m))) set-chars))))
    (dolist (s set-chars)
      (setf (gethash (car s) parts) (set-parts (car s) (cdr s) recorded)))
    (dolist (m modules)
      (let* ((unit (module-unit (first m) (fourth m) (gethash (fourth m) parts)))
             (cell (assoc unit sizes :test #'string=)))
        (setf (gethash (first m) unit-of) unit)
        (if cell
            (incf (cdr cell) (length (second m)))
            (push (cons unit (length (second m))) sizes))))
    (setf sizes (nreverse sizes))
    (let* ((shard (assign-shards sizes recorded *shard-count* :carry (not full-p)))
           (shard-of (lambda (m) (gethash (gethash (first m) unit-of) shard)))
           (rows (append (mapcar (lambda (s)
                                   (list (car s) (gethash (car s) shard)
                                         (count (car s) modules
                                                :key (lambda (m) (gethash (first m) unit-of)) :test #'string=)
                                         (cdr s)))
                                 sizes)
                         (unless full-p
                           (remove-if (lambda (r) (assoc (first r) sizes :test #'string=)) recorded)))))
      (loop for k from 1 to *shard-count*
            do (write-shard k
                            (loop for s in sizes when (= k (gethash (car s) shard)) collect (car s))
                            (remove-if-not (lambda (m) (= k (funcall shard-of m))) modules)
                            total-cases))
      (loop for k from (1+ *shard-count*) to 999
            for dir = (sibling-dir (shard-name k))
            for toml = (merge-pathnames "Cargo.toml" dir)
            when (and (probe-file toml)
                      (search "tools/rust-stylesheet-ratchet.lisp" (uiop:read-file-string toml)))
              do (uiop:delete-directory-tree dir :validate t))
      (write-umbrella *shard-count* (length modules) total-cases)
      (write-shard-table table-path rows)
      (write-workspace-profile *shard-count*)
      rows)))

(defun emit (out-dir &key sets (verbose t))
  "Generate the xslt30 crate and the manifest + expected texts under
   OUT-DIR. SETS limits to the named test sets. Returns the tally."
  (let* ((out-dir (pathname (concatenate 'string (string-right-trim "/" (namestring out-dir)) "/")))
         (*crate-root* (crate-root))
         ;; one revision for the whole crate, read before the first module
         (cl-xml-vocabularies/rust-stylesheet::*engine-revision* (swift-emit::engine-revision))
         ;; every module's header names the layout it is written into, not
         ;; the one-crate call (internal record of 2026-10-29 R4); no shard number, so a module's
         ;; text does not depend on where its set is placed
         (cl-xml-vocabularies/rust-stylesheet::*regenerate*
           "Regenerate: rust-xml-vocabularies tools/ratchet.sh (cl tools/rust-stylesheet-ratchet.lisp EMIT), which writes this module into its test set's shard crates/stylesheets/xslt30-NN (docs/aot-shards.tsv)")
         (catalog (parse-catalog))
         (modules '()) (manifest '())
         ;; every case's CLASS — compiled, door, skip, engine-refused,
         ;; printer-error — and its detail (the doors, the skip reason),
         ;; for the destination report (tools/rust-destination.lisp)
         (cases '())
         (skips (make-hash-table :test 'equal))
         (tally (list (cons :cases 0) (cons :compiled 0) (cons :doors 0) (cons :skipped 0)
                      (cons :engine-refused 0) (cons :printer-error 0))))
    (ensure-directories-exist (merge-pathnames "expected/" out-dir))
    (dolist (entry catalog)
      (destructuring-bind (set-name . ts-path) entry
        (when (or (null sets) (member set-name sets :test #'string=))
          (let* ((ts-doc (parse-xml-file ts-path))
                 (ts-root (cl-xml-vocabularies/dom:document-element ts-doc))
                 (ts-dir (make-pathname :defaults ts-path :name nil :type nil)))
            (dolist (tc (find-children ts-root "test-case"))
              (incf (cdr (assoc :cases tally)))
              (multiple-value-bind (ss-path src-path initial-template inline-p) (case-shape ts-root tc ts-dir out-dir)
                (if (null ss-path)
                    (progn (incf (cdr (assoc :skipped tally)))
                           (incf (gethash src-path skips 0))
                           (push (list set-name (attr tc "name") "skip" src-path) cases))
                    (let ((name (module-name set-name (attr tc "name"))))
                      (handler-case
                          ;; the printer's budget and the engine's, each
                          ;; bounded on its own inside
                          (sb-ext:with-timeout (+ *per-case-seconds* *engine-seconds* 5)
                            (let* ((ss-doc (parse-xml-file ss-path))
                                   (compiled (handler-case
                                                 (cl-xml-vocabularies/xslt::compile-stylesheet
                                                  ss-doc :base-uri (make-pathname :defaults ss-path :name nil :type nil))
                                               (error () nil))))
                              (if (null compiled)
                                  (progn (incf (cdr (assoc :engine-refused tally)))
                                         (push (list set-name (attr tc "name") "engine-refused" "") cases))
                                  (multiple-value-bind (text doors)
                                      (sb-ext:with-timeout *per-case-seconds*
                                        (render-module compiled name
                                                       (make-pathname :defaults ss-path :name nil :type nil)
                                                       ss-path))
                                    (if (null text)
                                        (progn (incf (cdr (assoc :doors tally)))
                                               (push (list set-name (attr tc "name") "door"
                                                           (format nil "~{~a~^ | ~}" doors))
                                                     cases))
                                        (multiple-value-bind (status answer)
                                            (engine-answer ss-doc
                                                           (and src-path
                                                                ;; an inline source has no base URI —
                                                                ;; the xslt30 driver's NAV:PARSE-XML of
                                                                ;; the content; the runner is told the same
                                                                (if inline-p
                                                                    (cl-xml-vocabularies/dom:parse-xml
                                                                     (uiop:read-file-string src-path :external-format :utf-8)
                                                                     ;; its DTD's external entities
                                                                     ;; resolve beside the test set,
                                                                     ;; as the xslt30 driver's do
                                                                     :location (merge-pathnames "inline.xml" ts-dir))
                                                                    (parse-xml-file src-path)))
                                                           compiled initial-template)
                                          (incf (cdr (assoc :compiled tally)))
                                          (push (list set-name (attr tc "name") "compiled" name) cases)
                                          (push (list name (if initial-template
                                                               (concatenate 'string text (entry-function initial-template (and src-path t)))
                                                               text)
                                                      (and initial-template t)
                                                      set-name)
                                                modules)
                                          (with-open-file (o (merge-pathnames (format nil "expected/~a.txt" name) out-dir)
                                                             :direction :output :if-exists :supersede :external-format :utf-8)
                                            (write-string answer o)
                                            (when (eq status :ok) (terpri o)))
                                          (push (list (attr tc "name") set-name name
                                                      (if src-path (namestring src-path) "-") status
                                                      (if inline-p "inline" "file"))
                                                manifest)))))))
                        (sb-ext:timeout () (incf (cdr (assoc :printer-error tally)))
                          (push (list set-name (attr tc "name") "printer-error" "timeout") cases))
                        (error (e)
                          (incf (cdr (assoc :printer-error tally)))
                          (push (list set-name (attr tc "name") "printer-error"
                                      (substitute #\Space #\Tab (substitute #\Space #\Newline (princ-to-string e))))
                                cases)
                          (when verbose (format t "~&  printer error in ~a: ~a~%" name
                                                (substitute #\Space #\Newline (princ-to-string e)))))))))))
          (when verbose (format t "~&  ~a: ~a~%" set-name tally) (finish-output)))))
    (setf modules (nreverse modules) manifest (nreverse manifest))
    ;; The crates: the shards by set, the umbrella, the set → shard table
    ;; (internal record of 2026-10-30).
    (write-crates modules (cdr (assoc :cases tally)) (null sets))
    ;; The manifest and the skip histogram.
    (with-open-file (o (merge-pathnames "manifest.tsv" out-dir) :direction :output :if-exists :supersede :external-format :utf-8)
      (dolist (row manifest)
        (format o "~{~a~^	~}~%" (list (first row) (second row) (third row) (fourth row) (string-downcase (fifth row))
                                         (sixth row)))))
    (with-open-file (o (merge-pathnames "cases.tsv" out-dir) :direction :output :if-exists :supersede :external-format :utf-8)
      (dolist (row (reverse cases))
        (format o "~{~a~^	~}~%" (mapcar (lambda (x) (substitute #\Space #\Tab (princ-to-string x))) row))))
    ;; The root the crate's paths are under, for the runner (XDM_CORPUS_ROOT)
    (with-open-file (o (merge-pathnames "corpus-root" out-dir) :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "~a~%" (string-right-trim "/" (namestring (xslt30-root)))))
    (with-open-file (o (merge-pathnames "skips.tsv" out-dir) :direction :output :if-exists :supersede :external-format :utf-8)
      (loop for reason being the hash-keys of skips using (hash-value n)
            do (format o "~a	~d~%" reason n)))
    (when verbose
      (format t "~&rust-ratchet: ~{~(~a~) ~d~^, ~} — crate ~a and ~d shards (~d modules)~%"
              (loop for c in tally append (list (car c) (cdr c))) (namestring *crate-root*) *shard-count* (length modules)))
    tally))
