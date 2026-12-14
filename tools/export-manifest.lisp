;;;; tools/export-manifest.lisp — the one manifest of what EXPORT-ALL wrote
;;;; (internal record of 2026-10-30 S4; Rust plan-0049 P1, R-C4, from its draft
;;;; internal record docs/investigations/plan-0049/r-cl-export-manifest.lisp there).
;;;;
;;;; WHY. Each port keeps a hand-written manifest of what it took from the
;;;; export (Rust docs/frozen-inputs.tsv, Swift Tests/frozen-exports.json),
;;;; in two formats, each stating the CL revision in free text, neither
;;;; covering the same files — and the generated tables in neither, or
;;;; frozen at three revisions between them (Rust plan-0049 S4). The
;;;; exporter knows what it wrote; it says so once, here, and a port's
;;;; freeze checks its copies against this file, vendored beside them,
;;;; instead of against a row someone typed.
;;;;
;;;; WHAT IT LISTS: exactly the files EXPORT-ALL wrote, as EXPORT-ALL names
;;;; them — never `what is in the directory': a stray file there is not the
;;;; export's, and a manifest that listed it would vouch for it (the draft
;;;; listed every file under the directory). Per file: its path relative to
;;;; the export directory, SHA-256 and byte count of its bytes as written,
;;;; its KIND, the engine revision, the emitter (the tools/ file) with its
;;;; version and its own SHA-256, and the corpus token the file states.
;;;;
;;;;   {"format":"cl-export-manifest",
;;;;   "version":1,
;;;;   "engine":{"revision":"<40 hex>","short":"<8>","dirty":false},
;;;;   "tables":"emitted before any case ran",
;;;;   "files":[
;;;;     {"path":"qt3-universe.json","sha256":…,"bytes":…,
;;;;      "kind":"export","engine-revision":"<8>",
;;;;      "emitter":"tools/emit-qt3-cases.lisp","emitter-version":3,
;;;;      "emitter-sha256":…,"corpus":"qt3tests-83993587711d"}, …
;;;;   ]}
;;;;
;;;; (each "files" row on a line of its own, indented by two spaces).
;;;;
;;;; Deterministic: rows sorted by path, no time, no host, no absolute
;;;; path; a second EXPORT-ALL of the same revision writes the same bytes
;;;; (internal record of 2026-10-30 H1). The digest is ironclad's, which the engine already
;;;; loads for fn:hash — the same bytes `shasum -a 256' reports.
;;;;
;;;; THE HEADER LAYOUT RULE (internal record of 2026-10-31 S3; Rust plan-0064 F1, Q3, R-3). Every
;;;; JSON file EXPORT-ALL writes, this manifest included, is one object laid
;;;; out so:
;;;;
;;;;   {MEMBER,
;;;;   MEMBER,
;;;;   …
;;;;   MEMBER}
;;;;
;;;; with a newline after the closing brace, and nothing after that. The
;;;; first member follows the `{' directly. Every later top-level member
;;;; begins a line of its own, in column 0, and the line before it ends with
;;;; the `,' that separates them. There is no other byte between top-level
;;;; members: no space, no indentation, no blank line, none around a key's
;;;; `:'. What lies INSIDE a member's value (its own line breaks, a row per
;;;; line) is the value's, and the rule says nothing about it. A port that
;;;; re-encodes an export byte for byte (Rust's Export::encode) therefore
;;;; needs no member NAME to place a line break, and a member added later
;;;; goes where every member goes. EXPORT-ALL runs HEADER-LAYOUT-PROBLEM over
;;;; every JSON file it wrote and refuses to finish over one that breaks the
;;;; rule, so a writer cannot drift from it unseen. The writers are
;;;; tools/emit-qt3-cases.lisp (EXPORT-CASES, WRITE-ORACLE,
;;;; EXPORT-QT4-ORACLE, EXPORT-XQUERY-CASES),
;;;; tools/emit-xquery-grammar.lisp (GRAMMAR-JSON) and this file. Until
;;;; internal record of 2026-10-31 the first line held two to five members, by format, so no
;;;; single rule described them.

(defpackage #:cl-xml-vocabularies/export-manifest
  (:use #:cl)
  (:export #:write-export-manifest #:file-sha256 #:engine-revision-full #:engine-dirty-p
           #:header-layout-problem))

(in-package #:cl-xml-vocabularies/export-manifest)

(defun git-output (&rest args)
  "git ARGS in the engine's checkout, its output trimmed."
  (string-trim '(#\Newline #\Space)
               (uiop:run-program (list* "git" "-C" (namestring (asdf:system-source-directory "cl-xml-vocabularies"))
                                        args)
                                 :output :string)))

(defun engine-revision-full () (git-output "rev-parse" "HEAD"))

(defun engine-revision-short ()
  "The revision every banner prints: tools/emit-swift.lisp's ENGINE-REVISION
   (8 hex digits, internal record of 2026-10-30 S3), loaded on first use."
  (unless (let ((p (find-package "CL-XML-VOCABULARIES/SWIFT-EMIT")))
            (and p (fboundp (find-symbol "ENGINE-REVISION" p))))
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/emit-swift.lisp")))
  (funcall (find-symbol "ENGINE-REVISION" "CL-XML-VOCABULARIES/SWIFT-EMIT")))

(defun engine-dirty-p ()
  "Does the checkout differ from its revision in a tracked file? An export
   made so is not the revision's, and says so."
  (plusp (length (git-output "status" "--porcelain" "--untracked-files=no"))))

(defun file-sha256 (path)
  "Lowercase hex SHA-256 of PATH's bytes."
  (funcall (find-symbol "BYTE-ARRAY-TO-HEX-STRING" "IRONCLAD")
           (funcall (find-symbol "DIGEST-FILE" "IRONCLAD") :sha256 path)))

(defun file-bytes (path)
  (with-open-file (in path :element-type '(unsigned-byte 8)) (file-length in)))

(defun header-layout-problem (source)
  "NIL when SOURCE, a JSON file's pathname or its octets, is laid out by
   THE HEADER LAYOUT RULE (this file's header); otherwise a string naming
   the byte and the member after which it is broken. It reads octets: JSON's
   structural bytes are ASCII, which no UTF-8 multibyte sequence contains.
   The values themselves are skipped whole, strings with their escapes, so
   a line break inside a value is the value's."
  (let* ((b (coerce (if (typep source '(or pathname string))
                        (with-open-file (in source :element-type '(unsigned-byte 8))
                          (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                            (read-sequence v in)
                            v))
                        source)
                    '(simple-array (unsigned-byte 8) (*))))
         (n (length b))
         (i 0)
         (key nil))
    (declare (type (simple-array (unsigned-byte 8) (*)) b) (type fixnum n i))
    (labels ((at (k) (if (< k n) (aref b k) -1))
             (fail (control &rest args)
               (return-from header-layout-problem
                 (format nil "byte ~d~@[, after member ~s~]: ~?" i key control args)))
             (skip-string ()
               ;; I at the opening quote; leaves I after the closing one
               (incf i)
               (loop (when (>= i n) (fail "a string is not closed"))
                     (case (aref b i)
                       (34 (incf i) (return))
                       (92 (incf i 2))
                       (t (incf i)))))
             (skip-value ()
               (case (at i)
                 (34 (skip-string))
                 ((123 91)
                  (let ((depth 0))
                    (declare (type fixnum depth))
                    (loop (when (>= i n) (fail "a value is not closed"))
                          (case (aref b i)
                            (34 (skip-string))
                            ((123 91) (incf depth) (incf i))
                            ((125 93) (decf depth) (incf i) (when (zerop depth) (return)))
                            (t (incf i))))))
                 ;; a number, true, false or null: up to a separator
                 (t (loop until (or (>= i n) (member (aref b i) '(44 125 93 32 9 10 13)))
                          do (incf i))))))
      (unless (eql (at 0) 123) (fail "the text is not a JSON object"))
      (setf i 1)
      (loop
        (unless (eql (at i) 34)
          (fail "a member's key must begin here, in column 0 (found ~:[byte ~d~;the end~])"
                (>= i n) (at i)))
        (let ((start i))
          (skip-string)
          (setf key (sb-ext:octets-to-string b :start (1+ start) :end (1- i) :external-format :utf-8)))
        (unless (eql (at i) 58) (fail "the key must be followed by `:' directly"))
        (incf i)
        (skip-value)
        (cond ((and (eql (at i) 44) (eql (at (1+ i)) 10)) (incf i 2))
              ((and (eql (at i) 125) (eql (at (1+ i)) 10) (= (+ i 2) n)) (return nil))
              (t (fail "a member must be followed by `,' and a newline, or the last by `}', a newline and the end")))))))

(defun json-string (s)
  (with-output-to-string (o)
    (write-char #\" o)
    (loop for c across (princ-to-string s)
          do (case c
               (#\" (write-string "\\\"" o))
               (#\\ (write-string "\\\\" o))
               (t (write-char c o))))
    (write-char #\" o)))

(defun corpus-token (path)
  "The \"corpus\" a JSON file states in its first 4 KB, or NIL: the
   string itself (the universe's \"qt3tests-…\"), or an object's
   \"commit\" (qt4-xpath-oracle.json's {\"name\",\"upstream\",\"commit\",…})."
  (when (string-equal (pathname-type path) "json")
    (with-open-file (in path :external-format :utf-8)
      (let* ((buf (make-string 4096))
             (head (subseq buf 0 (read-sequence buf in))))
        (flet ((string-at (start)
                 (let ((end (position #\" head :start start)))
                   (and end (subseq head start end)))))
          (let ((plain (search "\"corpus\":\"" head))
                (object (search "\"corpus\":{" head)))
            (cond (plain (string-at (+ plain 10)))
                  (object
                   (let ((name (search "\"name\":\"" head :start2 object))
                         (commit (search "\"commit\":\"" head :start2 object)))
                     (and name commit
                          (format nil "~a-~a" (string-at (+ name 8))
                                  (let ((c (string-at (+ commit 10))))
                                    (subseq c 0 (min 12 (length c)))))))))))))))

(defun stated-version (path)
  "The \"version\" a JSON file's header states (its first member that
   name, in the first 4 KB), or NIL."
  (when (string-equal (pathname-type path) "json")
    (with-open-file (in path :external-format :utf-8)
      (let* ((buf (make-string 4096))
             (head (subseq buf 0 (read-sequence buf in)))
             (at (search "\"version\":" head)))
        (and at (parse-integer head :start (+ at 10) :junk-allowed t))))))

(defun write-export-manifest (directory entries)
  "Write DIRECTORY/export-manifest.json over ENTRIES, the files EXPORT-ALL
   wrote: each (PATH KIND EMITTER EMITTER-VERSION), PATH absolute and under
   DIRECTORY, EMITTER the tools/ file relative to the project root,
   EMITTER-VERSION NIL for a JSON file whose header states its own
   \"version\" (STATED-VERSION). A PATH
   outside DIRECTORY, missing, or named twice is refused: the manifest
   vouches for what it lists. Answers the manifest's pathname."
  (let* ((dir (uiop:ensure-directory-pathname (truename directory)))
         (root (asdf:system-source-directory "cl-xml-vocabularies"))
         (short (engine-revision-short))
         (rows (sort (loop for (path kind emitter version) in entries
                           for true = (or (probe-file path)
                                          (error "export-manifest: ~a was not written" path))
                           for rel = (enough-namestring true dir)
                           do (when (uiop:absolute-pathname-p rel)
                                (error "export-manifest: ~a is not under ~a" true dir))
                           collect (list rel true kind emitter
                                         (or version (stated-version true)
                                             (error "export-manifest: ~a states no version" true))))
                     #'string< :key #'first))
         (out (merge-pathnames "export-manifest.json" dir)))
    (loop for (a b) on rows
          when (and b (string= (first a) (first b)))
            do (error "export-manifest: ~a listed twice" (first a)))
    (with-open-file (o out :direction :output :if-exists :supersede
                           :if-does-not-exist :create :external-format :utf-8)
      ;; THE HEADER LAYOUT RULE (above): each member after the first on a
      ;; line of its own, in column 0 (internal record of 2026-10-31 S3)
      (format o "{\"format\":\"cl-export-manifest\",~%\"version\":1,~%")
      (format o "\"engine\":{\"revision\":~a,\"short\":~a,\"dirty\":~:[false~;true~]},~%"
              (json-string (engine-revision-full)) (json-string short) (engine-dirty-p))
      (format o "\"tables\":\"emitted before any case ran\",~%\"files\":[")
      (loop for (rel true kind emitter version) in rows
            for first = t then nil
            for corpus = (corpus-token true)
            do (format o "~:[,~;~]~%  {\"path\":~a,\"sha256\":\"~a\",\"bytes\":~d,\"kind\":~a,\"engine-revision\":~a,\"emitter\":~a,\"emitter-version\":~d,\"emitter-sha256\":\"~a\"~@[,\"corpus\":~a~]}"
                       first (json-string rel) (file-sha256 true) (file-bytes true)
                       (json-string kind) (json-string short) (json-string emitter) version
                       (file-sha256 (merge-pathnames emitter root))
                       (and corpus (json-string corpus))))
      (format o "~%]}~%"))
    out))
