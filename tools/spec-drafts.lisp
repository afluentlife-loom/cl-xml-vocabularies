;;;; tools/spec-drafts.lisp — the register of held spec revisions
;;;; (specs/drafts/register.xml): read it, resolve KEY@REV, check it.
;;;;
;;;; WHY. A QT4 Community Group draft is edited in place behind an undated
;;;; URL. Until internal record of 2026-10-31 each was tracked under one fixed name
;;;; (specs/xpath-40.xml) and OVERWRITTEN when a newer draft was adopted, so
;;;; the revision a citation was written against survived only as a git
;;;; coordinate (git show 06cfdbfe~1:specs/…), which history clean-up would
;;;; erase. internal record of 2026-10-31 R3 needed more: the current value is OUR READING of
;;;; the Editor's Drafts of 15 September 2026, and the current drafts are
;;;; silent, so the sentence the reading keeps can be quoted only from that
;;;; revision. David, 2026-10-31: academic citation of internet documents
;;;; includes the retrieval date, so there is precedent; keep dated drafts.
;;;;
;;;; THE IDENTITY. A revision is KEY@DATE: spec-queries' document key and
;;;; the draft's OWN date, the one its date line prints (fn-40@2026-09-15).
;;;; The current revision is named the same way, so naming a revision never
;;;; depends on whether it has been superseded yet. KEY@SHA16 — the first
;;;; hex digits of the retrieval's SHA-256, as *DRAFT-REVISIONS* in
;;;; tools/citation-target-check.lisp and internal record of 2026-10-30's errata design write a
;;;; revision — resolves to the same entry. KEY alone is the current one.
;;;;
;;;; THE CHECK (CHECK), every row from the files, never from the register's
;;;; own say-so: the register validates against register.rnc; every file's
;;;; SHA-256 and size are the register's; every git-history source's blob is
;;;; its file's git blob id, recomputed (its locator is the PATH it was
;;;; tracked at, with no commit since internal record of 2026-11-05 S7); every revision's title and date
;;;; line are in its converted document's markup at the anchor the register
;;;; names, and the date line spells the revision's date; a converted file's
;;;; {xml-fix} header and a retrieved file's own bytes both hash to the
;;;; revision's retrieval; one current revision per key, at the path
;;;; spec-queries tracks it under; every current revision's retrieved HTML
;;;; tracked (below); and every file under specs/drafts/ is registered.
;;;;
;;;; ADOPTING A NEWER DRAFT (internal record of 2026-10-31 R2, amended by internal record of 2026-11-01, internal record of 2026-11-04
;;;; and internal record of 2026-11-04) is ONE CALL, run first on a scratch copy of the tree:
;;;;   (spec-drafts:supersede "KEY" #p".../retrieved.html"
;;;;     :url URL :retrieved "YYYY-MM-DD" :at "…T…Z" :last-modified "…"
;;;;     :step "plan-NNNN#Sn" :root #p"/scratch/copy/")
;;;; which does every step below and reports each (SUPERSEDE's docstring);
;;;; then the same call on the tree, and ONE commit of what it wrote. The
;;;; register names the adopting STEP (adopted by=, superseded by=), never a
;;;; commit (David, 2026-11-04, internal record of 2026-10-31 Q4): the adopting record carries
;;;; the commit, so a history rewrite stales nothing here and no second
;;;; commit writes the first's hash. An adoption from before plan records is
;;;; recorded-by= the step that recorded it with its commit (internal record of 2026-10-31 S1);
;;;; CHECK holds every name to a step of a record under internal record docs/investigations/
;;;; (RECORD-STEP-P). What SUPERSEDE does not do is the engine's half:
;;;; derived tables and grammars stay at the draft they were rendered from
;;;; until a plan adopts the draft's engine changes (internal record of 2026-10-31 H1, internal record of 2026-11-04),
;;;; and *DRAFT-REVISIONS* in tools/citation-target-check.lisp is updated by
;;;; hand to the :sha16 it returns, its review queue read. The steps, in
;;;; ONE commit: the current specs/STEM.xml moves byte for byte to
;;;; specs/drafts/STEM-YYYYMMDD.xml and its entry becomes superseded; the
;;;; new retrieval is converted into specs/STEM.xml; and the new retrieval's
;;;; HTML ITSELF is committed as specs/drafts/STEM-YYYYMMDD.html (the new
;;;; draft's own date), registered on the new current entry as its
;;;; form="retrieved" file. Until internal record of 2026-11-01 the current HTML stayed in the
;;;; ignored specs/retrieved/ until superseded, and the 13 October 2026 HTML
;;;; of all seven QT4 drafts was lost that way: fetched on another host,
;;;; overwritten by the next fetch. CHECK refuses a current entry without
;;;; its tracked HTML, beyond *CURRENT-WITHOUT-HTML*, the entries adopted
;;;; before the rule with no copy held anywhere (none since internal record of 2026-11-05 S5).
;;;;   A WIKI PAGE (XForms 2.0) is adopted by the same steps BY HAND, as
;;;; internal record of 2026-11-05 S5 adopted MediaWiki revision 2857: SUPERSEDE wants a
;;;; SPEC-CONVERT source for the key, a date line that ends in the draft's
;;;; date (the wiki's footer ends `…, at 14:48.'), and an {xml-fix} header
;;;; that carries that date line verbatim, and XForms' has none of the three.
;;;; Its header is a person's to rewrite; the register entry is written to
;;;; the same shape SUPERSEDE writes; CHECK then judges it like any other.
;;;;
;;;; THEN, CONTINUITY (internal record of 2026-11-04; David, 2026-11-04: a stable anchor makes the
;;;; check cheap, and without one a fuller text examination confirms
;;;; continuity of reference). Once the new draft is registered, run
;;;;   (spec-continuity:adoption-report "KEY" "PREVIOUS-DATE" nil)
;;;; (tools/spec-continuity.lisp) over EVERY anchor citation of that key:
;;;; each plain one read from the previous current revision, each
;;;; spec:KEY@REV one from its REV. It prints FIRST how many citations tier 1
;;;; settles unread (the same anchor with the same verbatim title; 95.5% from
;;;; 15 September and 96.5% from 13 October to 28 October 2026), then tier
;;;; 2's verdict on every other anchor, with its evidence:
;;;;   :continuous   re-cite plainly, spec:KEY#ANCHOR, with the NEW title;
;;;;   :successor    re-cite the successor, spec:KEY#SUCCESSOR, with its title;
;;;;   :changed, :no-successor
;;;;                 cite the previous revision, spec:KEY@PREVIOUS-DATE#ANCHOR
;;;;                 with the title as written, and list it for a person;
;;;; and, whatever the verdict, a citation a recorded decision pins to a
;;;; revision stays at it (the current value, David 2026-10-31), as does one
;;;; whose claim the new text would make false. A :mismatch from
;;;; citation-targets' JUDGE-FRAGMENT (a cited title the text its anchor
;;;; marks does not hold: the anchor was retitled under the citation) and a
;;;; :ghost there (the anchor is gone) are no longer a person's first call:
;;;; each routes to (spec-continuity:continuity KEY ANCHOR PREVIOUS-DATE nil),
;;;; and only its :changed and :no-successor reach a person. LAST, apart from
;;;; the verdicts and changing none, the report prints tier 2's ADVISORY list
;;;; (internal record of 2026-11-05 S6; David, 2026-11-05): every title-stable anchor, cited or
;;;; not, whose text is nearer another section, with its citing lines — tier
;;;; 1's blind spot (#shallow-copy, #id-record-test from 15 September), for a
;;;; person to read.
;;;;
;;;; Usage, the engine loaded:
;;;;   (load "tools/spec-drafts.lisp")
;;;;   (spec-drafts:resolve "fn-40@2026-09-15")  ; => "specs/drafts/…-20260915.xml"
;;;;   (spec-drafts:check :verbose t)

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-xml-vocabularies/relaxng")

(defpackage #:spec-drafts
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng))
  (:export #:revisions #:split-key #:find-revision #:resolve #:check
           #:supersede #:record-step-p
           #:*register* #:*root*))

(in-package #:spec-drafts)

(defparameter *root* nil
  "The checkout whose specs/ is read; NIL means the cl-xml-vocabularies
   system's source directory. Bind it to read another tree.")

(defparameter *register* nil
  "The register file; NIL means ROOT's specs/drafts/register.xml. Bind it
   to a planted register to falsify what reads it (internal record of 2026-10-31 S5).")

(defun root ()
  (or *root* (asdf:system-source-directory :cl-xml-vocabularies)))

(defun register-path ()
  "*REGISTER*, else ROOT's specs/drafts/register.xml — asked for through
   SPEC-COPIES:REQUIRE-COPY when it is this checkout's and absent, so the cell
   reading it skips by its name (internal record of 2026-12-01)."
  (or *register*
      (let ((path (merge-pathnames "specs/drafts/register.xml" (root))))
        (when (and (null *root*) (not (probe-file path)))
          (unless (find-package "SPEC-COPIES")
            (asdf:load-system "cl-xml-vocabularies/spec-copies"))
          (funcall (find-symbol "REQUIRE-COPY" "SPEC-COPIES") "drafts/register.xml"))
        path)))

;;; ------------------------------------------------------------ the DOM

(defun elements (node &optional local)
  "NODE's element children, those named LOCAL when it is given."
  (remove-if-not (lambda (c) (and (eq (dom:node-type c) :element)
                                  (or (null local) (string= (dom:local-name c) local))))
                 (dom:child-nodes node)))

(defun attr (node local)
  (dolist (a (dom:attributes node))
    (when (and (member (dom:namespace-uri a) '(nil "") :test #'equal)
               (string= (dom:local-name a) local))
      (return (dom:string-value a)))))

(defun normalized (string)
  "STRING with runs of whitespace (no-break space included) as one space, trimmed."
  (let ((out (make-string-output-stream)) (pending nil) (started nil))
    (loop for c across string
          do (if (member c (list #\Space #\Tab #\Newline #\Return #\Page (code-char #xA0)))
                 (setf pending started)
                 (progn (when pending (write-char #\Space out))
                        (setf pending nil started t)
                        (write-char c out))))
    (get-output-stream-string out)))

(defun document-element (path)
  (find :element (dom:child-nodes (dom:parse-xml (uiop:read-file-string path :external-format :utf-8)))
        :key #'dom:node-type))

(defun document-element-of-string (text)
  "DOCUMENT-ELEMENT of the XML TEXT, a document not yet written anywhere."
  (find :element (dom:child-nodes (dom:parse-xml text)) :key #'dom:node-type))

(defun anchor-text (root id)
  "The normalised text the element carrying @id = ID in ROOT's tree holds,
   or its parent's when it holds none: a QT4 draft marks its title and its
   date line with an empty <a id=…/> inside the heading, the W3C wiki with
   the id on the element itself. NIL when no element carries ID."
  (labels ((walk (n)
             (dolist (c (elements n))
               (when (equal (attr c "id") id)
                 (return-from anchor-text
                   (let ((own (normalized (dom:string-value c))))
                     (if (plusp (length own))
                         own
                         (normalized (dom:string-value (dom:parent-node c)))))))
               (walk c))))
    (walk root)
    nil))

(defun file-sha256 (path)
  "Lowercase hex SHA-256 of PATH's bytes (ironclad, which the engine loads)."
  (funcall (find-symbol "BYTE-ARRAY-TO-HEX-STRING" "IRONCLAD")
           (funcall (find-symbol "DIGEST-FILE" "IRONCLAD") :sha256 path)))

(defun file-bytes (path)
  (with-open-file (in path :element-type '(unsigned-byte 8)) (file-length in)))

(defun git-blob (path)
  "The git blob id of PATH's bytes, lowercase hex: SHA-1 of `blob N' NUL
   and the bytes, as git hash-object computes it, with no repository asked.
   A git-history source names its file by this alone since internal record of 2026-11-05 S7, so
   CHECK recomputes it from the file."
  (let* ((n (file-bytes path))
         (bytes (make-array n :element-type '(unsigned-byte 8)))
         (head (map '(vector (unsigned-byte 8)) #'char-code (format nil "blob ~D~C" n (code-char 0))))
         (digest (funcall (find-symbol "MAKE-DIGEST" "IRONCLAD") :sha1)))
    (with-open-file (in path :element-type '(unsigned-byte 8)) (read-sequence bytes in))
    (funcall (find-symbol "UPDATE-DIGEST" "IRONCLAD") digest head)
    (funcall (find-symbol "UPDATE-DIGEST" "IRONCLAD") digest bytes)
    (funcall (find-symbol "BYTE-ARRAY-TO-HEX-STRING" "IRONCLAD")
             (funcall (find-symbol "PRODUCE-DIGEST" "IRONCLAD") digest))))

(defun header-retrieval-sha256 (path)
  "The first SHA-256 an {xml-fix} header records in PATH's first 4000
   characters — the retrieval its body was converted from — or NIL."
  (with-open-file (s path :external-format :utf-8)
    (let* ((head (make-string 4000))
           (text (subseq head 0 (read-sequence head s)))
           (open (search "{xml-fix}" text))
           (at (and open (search "sha256" text :start2 open)))
           (start (and at (position-if (lambda (c) (digit-char-p c 16)) text :start (+ at 6)))))
      (when (and start (<= (+ start 64) (length text))
                 (every (lambda (c) (digit-char-p c 16)) (subseq text start (+ start 64))))
        (string-downcase (subseq text start (+ start 64)))))))

(defun revisions (&optional (path (register-path)))
  "Every revision the register at PATH names, in its order, as plists:
   :key :date :status, :title and :date-line (each (ANCHOR TEXT)),
   :retrieval-sha256, :licence, :adopted and :superseded — each (ATTRIBUTE
   STEP DATE), ATTRIBUTE \"by\" or \"recorded-by\" and STEP plan-NNNN#Sn
   (internal record of 2026-11-04 S6), NIL when absent — and :files — one plist per file, :path
   (repository-relative) :form :sha256 :bytes :source-kind, and the
   source's :locator and :blob (a git-history source's PATH and git blob
   id, internal record of 2026-11-05 S7; NIL where the source has none)."
  (flet ((text-of (e) (normalized (dom:string-value e)))
         (one (e local) (first (elements e local)))
         (step-of (e)
           (and e (let ((by (attr e "by")) (recorded (attr e "recorded-by")))
                    (list (if by "by" "recorded-by") (or by recorded) (attr e "date"))))))
    (loop for r in (elements (document-element path) "revision")
          collect (list :key (attr r "key") :date (attr r "date") :status (attr r "status")
                        :title (let ((e (one r "title"))) (list (attr e "anchor") (text-of e)))
                        :date-line (let ((e (one r "date-line"))) (list (attr e "anchor") (text-of e)))
                        :retrieval-sha256 (attr (one r "retrieval") "sha256")
                        :licence (attr (one r "licence") "ref")
                        :adopted (step-of (one r "adopted"))
                        :superseded (step-of (one r "superseded"))
                        :files (loop for f in (elements r "file")
                                     collect (list :path (attr f "path") :form (attr f "form")
                                                   :sha256 (attr f "sha256")
                                                   :bytes (parse-integer (attr f "bytes"))
                                                   :source-kind (attr (one f "source") "kind")
                                                   :locator (attr (one f "source") "locator")
                                                   :blob (attr (one f "source") "blob")))))))

(defun split-key (key)
  "KEY — a keyword (:fn-40, :|FN-40@2026-09-15|) or a string (\"fn-40\",
   \"fn-40@edfe2336af163f04\") — as (values BASE REV): BASE the lower-case
   document key, REV the text after `@', or NIL for the current revision."
  (let* ((s (string-downcase (string key)))
         (at (position #\@ s)))
    (if at
        (values (subseq s 0 at) (subseq s (1+ at)))
        (values s nil))))

(defun find-revision (base rev &optional (revisions (revisions)))
  "The register's revision of document BASE named REV: its date
   (YYYY-MM-DD), or a prefix of at least 8 hex digits of its retrieval
   SHA-256; NIL REV names the current one. Errors when nothing, or more
   than one revision, answers — a revision name must be an identity."
  (let ((hits (remove-if-not
               (lambda (r)
                 (and (string= (getf r :key) base)
                      (cond ((null rev) (string= (getf r :status) "current"))
                            ((string= rev (getf r :date)))
                            ((and (>= (length rev) 8) (every (lambda (c) (digit-char-p c 16)) rev))
                             (eql 0 (search rev (getf r :retrieval-sha256)))))))
               revisions)))
    (cond ((null hits)
           (error "spec-drafts: no revision ~A~@[@~A~] in the register (held: ~{~A~^ ~})" base rev
                  (loop for r in revisions when (string= (getf r :key) base)
                        collect (format nil "~A@~A" base (getf r :date)))))
          ((rest hits)
           (error "spec-drafts: ~A@~A names ~D revisions" base rev (length hits)))
          (t (first hits)))))

(defun resolve (key)
  "KEY@REV (see SPLIT-KEY) as (values PATH REVISION CURRENT-P): PATH the
   repository-relative path of the revision's CONVERTED file, the one
   spec-queries parses; REVISION the register's plist; CURRENT-P true when
   it is the current revision."
  (multiple-value-bind (base rev) (split-key key)
    (let* ((r (find-revision base rev))
           (f (find "converted" (getf r :files) :key (lambda (f) (getf f :form)) :test #'string=)))
      (values (getf f :path) r (string= (getf r :status) "current")))))

(defun spelled-date (iso)
  "2026-09-15 as a draft's date line spells it: \"15 September 2026\"."
  (let ((y (subseq iso 0 4))
        (m (parse-integer iso :start 5 :end 7))
        (d (parse-integer iso :start 8 :end 10)))
    (format nil "~D ~A ~A" d
            (nth (1- m) '("January" "February" "March" "April" "May" "June" "July"
                          "August" "September" "October" "November" "December"))
            y)))

(defun tracked-file-of (key)
  "spec-queries' tracked file for KEY, \"specs/…\", when spec-queries is
   loaded and tracks KEY; NIL otherwise."
  (let* ((s (find-symbol "*SPEC-FILES*" "SPEC-QUERIES"))
         (files (and s (boundp s) (symbol-value s)))
         (file (cdr (assoc (intern (string-upcase key) :keyword) files))))
    (and file (concatenate 'string "specs/" file))))

(defparameter *current-without-html*
  ;; empty since internal record of 2026-11-05 S5 (2026-11-05): its one line, xforms-20@2026-04-02,
  ;; went when revision 2857 was adopted with its HTML tracked
  '()
  "Current revisions that may stand WITHOUT their retrieved HTML, as
   (KEY@DATE . WHY): each adopted before internal record of 2026-11-01 made the HTML part of
   adoption, with no copy of it held. The list may only shrink. CHECK reds
   an entry here that has gained its HTML or is no longer current, so a
   line cannot outlive what it excuses, and a new adoption cannot be added
   without a conspicuous edit here.")

(defun record-step-p (step &optional (root (root)))
  "Is STEP, plan-NNNN#Sn, a step of an investigation record under ROOT —
   internal record docs/investigations/plan-NNNN-….xml, whose record is plan-NNNN and which
   has <step id=\"Sn\">? The register names the step that adopted a
   revision, and the record carries the commit (internal record of 2026-11-04 S6); this is what
   holds the name to something that exists."
  (let ((hash (position #\# step)))
    (and hash
         (let* ((id (subseq step 0 hash))
                (sn (subseq step (1+ hash)))
                (file (first (directory (merge-pathnames (format nil "docs/investigations/~A-*.xml" id) root)))))
           (and file
                (let ((text (uiop:read-file-string file :external-format :utf-8)))
                  (and (search (format nil "id=\"~A\"" id) text)
                       (search (format nil "<step id=\"~A\"" sn) text)
                       t)))))))

(defun check (&key verbose (stream *standard-output*))
  "The register against the files, (values PASS FAIL): see the file
   header for the rows. Each converted document is parsed once, for its
   title and date line; a retrieved HTML file is checked by its bytes."
  (let ((pass 0) (fail 0) (root (root)))
    (flet ((note (ok fmt &rest args)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok))
               (format stream "~&  ~:[FAIL~;pass~]  spec-drafts ~?~%" ok fmt args))))
      ;; 1. the grammar
      (let ((valid (ignore-errors
                    (rng:validate (rng::compile-compact
                                   (uiop:read-file-string (merge-pathnames "specs/drafts/register.rnc" root)))
                                  (document-element (register-path))))))
        (note valid "register-valid — ~:[does not validate~;validates~] against register.rnc" valid))
      (let ((revisions (revisions)))
        (dolist (r revisions)
          (let ((name (format nil "~A@~A" (getf r :key) (getf r :date))))
            ;; 2. every file's bytes are the register's
            (dolist (f (getf r :files))
              (let* ((path (merge-pathnames (getf f :path) root))
                     (there (probe-file path))
                     (sha (and there (file-sha256 path)))
                     (bytes (and there (file-bytes path))))
                (note (and there (string= sha (getf f :sha256)) (= bytes (getf f :bytes)))
                      "~A file ~A — ~:[ABSENT~;~:*sha256 ~A, ~D bytes~@[ (register: ~A)~]~]"
                      name (getf f :path) (and sha (subseq sha 0 16)) bytes
                      (and sha (string/= sha (getf f :sha256)) (subseq (getf f :sha256) 0 16)))
                ;; 2b. a git-history source names the bytes by their blob
                ;;     alone (no commit since internal record of 2026-11-05 S7), so the blob is
                ;;     recomputed from the file
                (when (and there (equal (getf f :source-kind) "git-history"))
                  (let ((blob (git-blob path)))
                    (note (equal blob (getf f :blob))
                          "~A ~A git-history blob — ~A~@[ (register: ~A)~], tracked at ~A"
                          name (getf f :path) blob
                          (and (not (equal blob (getf f :blob))) (getf f :blob))
                          (getf f :locator))))
                ;; 3. the bytes are the retrieval's: the HTML itself, or the
                ;;    converted file's {xml-fix} header record of it
                (when there
                  (let ((claimed (if (string= (getf f :form) "retrieved")
                                     sha
                                     (header-retrieval-sha256 path))))
                    (note (equal claimed (getf r :retrieval-sha256))
                          "~A ~A is the retrieval ~A — ~:[~A~;~:*~A~]" name (getf f :form)
                          (subseq (getf r :retrieval-sha256) 0 16)
                          (and claimed (string= claimed (getf r :retrieval-sha256)) "it is")
                          (if claimed (format nil "its ~:[header records~;bytes hash to~] ~A"
                                              (string= (getf f :form) "retrieved") (subseq claimed 0 16))
                              "no {xml-fix} sha256 to say"))))))
            ;; 3b. who adopted it, and who superseded it: a step of a record
            ;; (internal record of 2026-11-04 S6) — a superseded revision names both, a current
            ;; one only its adoption
            (let ((current-p (string= (getf r :status) "current")))
              (note (and (getf r :adopted) (if current-p (null (getf r :superseded)) (getf r :superseded)))
                    "~A names its ~:[adoption and its supersession~;adoption only~]" name current-p)
              (loop for (element field) in (list (list "adopted" (getf r :adopted))
                                                 (list "superseded" (getf r :superseded)))
                    when field
                      do (destructuring-bind (how step date) field
                           (declare (ignore date))
                           (note (record-step-p step root) "~A ~A ~A=~A — ~:[names no step of a record under internal record docs/investigations/~;a step of its record~]"
                                 name element how step (record-step-p step root)))))
            ;; 4. the document's own title and date line, and the date spelled in it
            (let* ((f (find "converted" (getf r :files) :key (lambda (f) (getf f :form)) :test #'string=))
                   (path (and f (merge-pathnames (getf f :path) root)))
                   (doc (and path (probe-file path) (ignore-errors (document-element path)))))
              (note doc "~A converted file parses" name)
              (when doc
                (destructuring-bind ((tanchor title) (danchor line)) (list (getf r :title) (getf r :date-line))
                  (let ((got-title (anchor-text doc tanchor)) (got-line (anchor-text doc danchor)))
                    (note (and got-title (search title got-title))
                          "~A title at #~A — ~S~@[ (the document: ~S)~]" name tanchor title
                          (and (not (and got-title (search title got-title))) got-title))
                    (note (and got-line (search line got-line))
                          "~A date line at #~A — ~S~@[ (the document: ~S)~]" name danchor line
                          (and (not (and got-line (search line got-line))) got-line))
                    (note (search (spelled-date (getf r :date)) line)
                          "~A date line spells ~A" name (spelled-date (getf r :date)))))))))
        ;; 5. per key: one current revision, dates unique, the current one
        ;;    at the path spec-queries tracks, the superseded under drafts/
        (dolist (key (remove-duplicates (mapcar (lambda (r) (getf r :key)) revisions) :test #'string=))
          (let* ((mine (remove key revisions :key (lambda (r) (getf r :key)) :test-not #'string=))
                 (current (remove "current" mine :key (lambda (r) (getf r :status)) :test-not #'string=))
                 (dates (mapcar (lambda (r) (getf r :date)) mine))
                 (tracked (tracked-file-of key))
                 (current-file (and current (getf (first (getf (first current) :files)) :path))))
            (note (= 1 (length current)) "~A has one current revision (~D)" key (length current))
            (note (= (length dates) (length (remove-duplicates dates :test #'string=)))
                  "~A revisions have distinct dates (~{~A~^ ~})" key dates)
            ;; 5b. the current revision's retrieved HTML is TRACKED, as
            ;;     specs/drafts/STEM-YYYYMMDD.html (internal record of 2026-11-01), or the
            ;;     revision is one *CURRENT-WITHOUT-HTML* names — and an
            ;;     excuse that no longer describes anything reds too
            (dolist (r current)
              (let* ((name (format nil "~A@~A" key (getf r :date)))
                     (want (and current-file
                                (format nil "specs/drafts/~A-~A.html"
                                        (pathname-name current-file) (remove #\- (getf r :date)))))
                     (html (find "retrieved" (getf r :files) :key (lambda (f) (getf f :form)) :test #'string=))
                     (excused (assoc name *current-without-html* :test #'string=)))
                (note (if excused (null html) (and html (equal (getf html :path) want)))
                      "~A current retrieved HTML tracked — ~A" name
                      (cond ((and excused html)
                             (format nil "~A, but *CURRENT-WITHOUT-HTML* still excuses it: delete that line"
                                     (getf html :path)))
                            (excused (format nil "none, excused: ~A" (cdr excused)))
                            ((null html) (format nil "ABSENT: commit it as ~A" want))
                            ((equal (getf html :path) want) want)
                            (t (format nil "~A, not ~A" (getf html :path) want))))))
            (when tracked
              (note (equal tracked current-file) "~A current revision is spec-queries' ~A~@[, not ~A~]"
                    key tracked (and (not (equal tracked current-file)) current-file)))
            (dolist (r mine)
              (when (string= (getf r :status) "superseded")
                (dolist (f (getf r :files))
                  (note (eql 0 (search "specs/drafts/" (getf f :path)))
                        "~A@~A superseded file under specs/drafts/ — ~A" key (getf r :date) (getf f :path)))))))
        ;; 5c. each *CURRENT-WITHOUT-HTML* line names a current revision
        (dolist (x *current-without-html*)
          (let ((hit (find-if (lambda (r) (and (string= (getf r :status) "current")
                                               (string= (format nil "~A@~A" (getf r :key) (getf r :date)) (car x))))
                              revisions)))
            (note hit "~A excused from tracked HTML — ~:[names no current revision: delete that line~;a current revision~]"
                  (car x) hit)))
        ;; 6. every file under specs/drafts/ is the register, its grammar, or registered
        (let ((registered (loop for r in revisions append (mapcar (lambda (f) (getf f :path)) (getf r :files)))))
          (dolist (p (uiop:directory-files (merge-pathnames "specs/drafts/" root)))
            (let ((rel (concatenate 'string "specs/drafts/" (file-namestring p))))
              (unless (member (file-namestring p) '("register.xml" "register.rnc" ".DS_Store") :test #'string=)
                (note (member rel registered :test #'string=)
                      "~A ~:[is in specs/drafts/ but in no revision of the register~;registered~]"
                      rel (member rel registered :test #'string=))))))))
    (values pass fail)))

(defun %xml-text (s)
  "S escaped for an XML attribute or element: & < > \"."
  (with-output-to-string (out)
    (loop for c across s
          do (case c (#\& (write-string "&amp;" out)) (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out)) (#\" (write-string "&quot;" out))
               (t (write-char c out))))))

(defun %iso-date-of-line (line)
  "The date a draft's date line spells at its end, `… 28 October 2026', as
   2026-10-28 (SPELLED-DATE's inverse); an error when the line ends in no
   such date."
  (let* ((words (uiop:split-string (normalized line) :separator " "))
         (n (length words)))
    (or (and (>= n 3)
             (let ((day (ignore-errors (parse-integer (nth (- n 3) words))))
                   (month (position (nth (- n 2) words)
                                    '("January" "February" "March" "April" "May" "June" "July"
                                      "August" "September" "October" "November" "December")
                                    :test #'string=))
                   (year (ignore-errors (parse-integer (nth (- n 1) words)))))
               (and day month year (format nil "~4,'0D-~2,'0D-~2,'0D" year (1+ month) day))))
        (error "spec-drafts: the date line ~S ends in no date" line))))

(defun %git (root &rest args)
  "The trimmed output of git ARGS run in ROOT."
  (string-trim '(#\Space #\Newline)
               (uiop:run-program (list* "git" "-C" (namestring root) args) :output :string)))

(defun %retrieval-header (header old-line new-line retrieved bytes sha256)
  "HEADER, a converted file's {xml-fix} comment, rewritten for a new
   retrieval: the draft's date line OLD-LINE becomes NEW-LINE, `retrieved
   DATE.' RETRIEVED, and `Retrieved file: N bytes, sha256 HEX' BYTES and
   SHA256 — the three things internal record of 2026-10-31 S2 changed by hand in each header.
   Each must occur exactly once, or this is an error: a header of another
   shape is a person's to rewrite."
  (flet ((once (text regex replacement what)
           (let ((n (length (cl-ppcre:all-matches regex text))))
             (unless (= n 2)
               (error "spec-drafts: the header holds ~D of ~A, not one" (/ n 2) what))
             (cl-ppcre:regex-replace regex text replacement))))
    (let* ((line-regex (format nil "~{~A~^\\s+~}"
                               (mapcar #'cl-ppcre:quote-meta-chars
                                       (uiop:split-string (normalized old-line) :separator " "))))
           (h (once header line-regex new-line "the old date line")))
      (setf h (once h "retrieved\\s+\\d{4}-\\d{2}-\\d{2}" (format nil "retrieved ~A" retrieved) "a retrieval date"))
      (once h "Retrieved file: \\d+ bytes, sha256(\\s+)[0-9a-f]{64}"
            ;; \{1}, not \1: the digest's leading digits would extend the
            ;; register number
            (format nil "Retrieved file: ~D bytes, sha256\\{1}~A" bytes sha256) "a retrieved file's size and digest"))))

(defun supersede (key html &key url retrieved at last-modified step (adopted retrieved)
                              (root (root)) (continuity t) (stream *standard-output*))
  "ADOPT the newer draft of KEY whose served page is the file HTML, in the
   checkout ROOT (default this system's; a SCRATCH COPY to try it), by the
   procedure the file header states (internal record of 2026-10-31 R2, internal record of 2026-11-01, internal record of 2026-11-04;
   built by internal record of 2026-11-04 S6). URL and RETRIEVED (YYYY-MM-DD) are the
   retrieval's, AT and LAST-MODIFIED (optional) its time and the server's
   Last-Modified for the note; STEP is the plan step adopting it,
   plan-NNNN#Sn, written on the new entry's adopted and on the old one's
   superseded (never a commit: internal record of 2026-10-31 Q4); ADOPTED is the adoption's
   date.

   In order: (1) specs/STEM.xml moves byte for byte to
   specs/drafts/STEM-OLD.xml, its blob checked; (2) HTML is converted
   (spec-convert's CONVERT-FILE, under the document's declared encoding)
   under the old {xml-fix} header rewritten for the new retrieval
   (%RETRIEVAL-HEADER) into specs/STEM.xml; (3) HTML itself is committed
   beside it as specs/drafts/STEM-NEW.html (internal record of 2026-11-01: the current
   revision's retrieved HTML is tracked); (4) the register's current entry
   becomes superseded — its converted file at its drafts/ path, sourced
   from git history by its blob and the PATH it was tracked at, no commit
   (internal record of 2026-11-05 S7) — and the new current entry is written, its
   title and date line read from the converted document; (5) CHECK runs on
   ROOT; (6) with CONTINUITY, spec-continuity's ADOPTION-REPORT runs over
   every anchor citation of KEY from the previous revision. NEW is the new
   draft's own date, read off its date line.

   Returns a plist: :key :from :to :moved :converted :html :dropped (the
   characters CONVERT could not carry), :check (PASS FAIL), :continuity
   (ADOPTION-REPORT's plist) and :sha16 (what *DRAFT-REVISIONS* in
   tools/citation-target-check.lisp now acknowledges, by hand: that table
   is the review queue of what cites the moved draft). It does not
   regenerate a derived table or a grammar: adopting a draft and adopting
   its engine changes are two acts (internal record of 2026-10-31 H1), and ontology-freshness
   says which tables the new draft moved."
  (unless (find-package "SPEC-CONVERT")
    (load (merge-pathnames "tools/spec-convert.lisp" (asdf:system-source-directory :cl-xml-vocabularies))))
  (unless (and url retrieved step)
    (error "spec-drafts:supersede wants :url, :retrieved and :step"))
  (let* ((*root* root)
         (revisions (revisions))
         (current (find-revision key nil revisions))
         (old-date (getf current :date))
         (converted (getf (find "converted" (getf current :files) :key (lambda (f) (getf f :form)) :test #'string=) :path))
         (stem (pathname-name converted))
         (moved (format nil "specs/drafts/~A-~A.xml" stem (remove #\- old-date)))
         (old-file (merge-pathnames converted root))
         (encoding (third (funcall (find-symbol "DOCUMENT-SOURCE" "SPEC-CONVERT") stem)))
         (html-sha (file-sha256 html))
         (html-bytes (file-bytes html)))
    ;; (1) the current converted file moves to drafts/, byte for byte
    (uiop:copy-file old-file (merge-pathnames moved root))
    (unless (string= (file-sha256 old-file) (file-sha256 (merge-pathnames moved root)))
      (error "spec-drafts: ~A did not move byte for byte" converted))
    (let* ((blob (git-blob (merge-pathnames moved root)))
           (old-text (uiop:read-file-string old-file :external-format :utf-8))
           (header (funcall (find-symbol "SPLIT-TRACKED" "SPEC-CONVERT") old-text)))
      ;; (2) the new retrieval converted under the rewritten header
      (multiple-value-bind (body dropped) (funcall (find-symbol "CONVERT-FILE" "SPEC-CONVERT") html :encoding encoding)
        (let* ((body (funcall (find-symbol "BODY-AFTER-DECLARATION" "SPEC-CONVERT") body))
               (doc-of-body (document-element-of-string body))
               (date-anchor (first (getf current :date-line)))
               (title-anchor (first (getf current :title)))
               (new-line (or (anchor-text doc-of-body date-anchor)
                             (error "spec-drafts: the new draft has no #~A date line" date-anchor)))
               (new-title (or (anchor-text doc-of-body title-anchor) (second (getf current :title))))
               (new-date (%iso-date-of-line new-line))
               (html-path (format nil "specs/drafts/~A-~A.html" stem (remove #\- new-date))))
          ;; rendered whole before the file is opened, so a header of
          ;; another shape leaves the tracked file as it was
          (let ((new-header (%retrieval-header header (second (getf current :date-line)) new-line
                                               retrieved html-bytes html-sha)))
            (with-open-file (out old-file :direction :output :if-exists :supersede :external-format :utf-8)
              (write-string new-header out)
              (write-string body out)))
          ;; (3) the retrieved HTML, tracked while this revision is current
          (uiop:copy-file html (merge-pathnames html-path root))
          ;; (4) the register: the old entry superseded, the new one current
          (let* ((register (register-path))
                 (text (uiop:read-file-string register :external-format :utf-8))
                 (open (format nil "<revision key=\"~A\" date=\"~A\" status=\"current\">" key old-date))
                 (start (or (search open text) (error "spec-drafts: no current ~A@~A entry" key old-date)))
                 (start (or (position #\Newline text :end start :from-end t) 0))
                 (end (+ (search "</revision>" text :start2 start) (length "</revision>")))
                 (entry (subseq text (1+ start) end))
                 (licence (let* ((a (search "    <licence " entry)) (b (search "</licence>" entry :start2 a)))
                            (subseq entry a (+ b (length "</licence>")))))
                 (old-entry
                   (let ((e entry))
                     (flet ((swap (from to)
                              (let ((p (or (search from e) (error "spec-drafts: ~S is not in the ~A@~A entry" from key old-date))))
                                (setf e (concatenate 'string (subseq e 0 p) to (subseq e (+ p (length from))))))))
                       (swap "status=\"current\"" "status=\"superseded\"")
                       (swap (format nil "<file path=\"~A\" form=\"converted\"" converted)
                             (format nil "<file path=\"~A\" form=\"converted\"" moved))
                       (swap (format nil "<source kind=\"tracked\" locator=\"~A\"/>" converted)
                             ;; PATH and blob, no commit (internal record of 2026-11-05 S7)
                             (format nil "<source kind=\"git-history\" locator=\"~A\" blob=\"~A\"/>" converted blob))
                       (let* ((a (search "    <adopted " e)) (b (1+ (position #\Newline e :start a))))
                         (setf e (concatenate 'string (subseq e 0 b)
                                              (format nil "    <superseded by=\"~A\" date=\"~A\"/>~%" step adopted)
                                              (subseq e b))))
                       e)))
                 (new-file (merge-pathnames converted root))
                 (new-entry
                   (with-output-to-string (o)
                     (format o "  <revision key=\"~A\" date=\"~A\" status=\"current\">~%" key new-date)
                     (format o "    <title anchor=\"~A\">~A</title>~%" title-anchor (%xml-text new-title))
                     (format o "    <date-line anchor=\"~A\">~A</date-line>~%" date-anchor (%xml-text new-line))
                     (format o "    <retrieval kind=\"live\" url=\"~A\" date=\"~A\" bytes=\"~D\" sha256=\"~A\"/>~%"
                             (%xml-text url) retrieved html-bytes html-sha)
                     (format o "    <file path=\"~A\" form=\"converted\" sha256=\"~A\" bytes=\"~D\">~%      <source kind=\"tracked\" locator=\"~A\"/>~%    </file>~%"
                             converted (file-sha256 new-file) (file-bytes new-file) converted)
                     (format o "    <file path=\"~A\" form=\"retrieved\" sha256=\"~A\" bytes=\"~D\">~%      <source kind=\"live\" locator=\"~A\" retrieved=\"~A\"/>~%    </file>~%"
                             html-path html-sha html-bytes (%xml-text url) retrieved)
                     (format o "~A~%" licence)
                     (format o "    <adopted by=\"~A\" date=\"~A\"/>~%" step adopted)
                     (format o "    <note>Retrieved ~A~@[ (served with Last-Modified: ~A)~]; the draft's own date line is ~A. The retrieved HTML is tracked as ~A, these bytes as served, while this revision is current (internal record of 2026-11-01). Adopted by ~A through SPEC-DRAFTS:SUPERSEDE.</note>~%"
                             (or at retrieved) last-modified (subseq new-line (- (length new-line) (length (spelled-date new-date))))
                             html-path step)
                     (format o "  </revision>"))))
            (with-open-file (out register :direction :output :if-exists :supersede :external-format :utf-8)
              (write-string (subseq text 0 (1+ start)) out)
              (write-string old-entry out)
              (terpri out)
              (write-string new-entry out)
              (write-string (subseq text end) out)))
          ;; (5) the register's own check, on ROOT
          (multiple-value-bind (pass fail) (check :stream stream)
            (format stream "~&spec-drafts:supersede ~A ~A -> ~A: moved ~A, converted ~A (~D dropped), tracked ~A; CHECK pass ~D, fail ~D~%"
                    key old-date new-date moved converted dropped html-path pass fail)
            ;; (6) continuity over every anchor citation of KEY
            (let ((report (when continuity
                            (unless (find-package "SPEC-CONTINUITY")
                              (load (merge-pathnames "tools/spec-continuity.lisp" (asdf:system-source-directory :cl-xml-vocabularies))))
                            (funcall (find-symbol "ADOPTION-REPORT" "SPEC-CONTINUITY") key old-date nil :stream stream))))
              (list :key key :from old-date :to new-date :moved moved :converted converted :html html-path
                    :dropped dropped :check (list pass fail) :continuity report
                    :sha16 (subseq html-sha 0 16)))))))))
