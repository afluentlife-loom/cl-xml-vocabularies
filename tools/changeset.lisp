;;;; tools/changeset.lisp — definition-level changesets between sessions
;;;; (narrative changesets-2026-10; docs/design-changesets.md).
;;;;
;;;; Every session's worktree shares ONE git object store, so a commit-pinned
;;;; typed reference — rev:<repo>@<sha>/<path>#function(p::f) — resolves in
;;;; any of them. A changeset is a few such references: one XLink extended
;;;; link per definition that changed between BASE and THEIRS. The receiver
;;;; does not trust a description; it RESOLVES the references and decides,
;;;; per definition, three ways against its own worktree:
;;;;
;;;;   only theirs changed it   :take     (replace / insert / delete by identity)
;;;;   ours already equals it   :already
;;;;   both changed it          :conflict (one named definition, not a hunk)
;;;;
;;;; Definitions compare by TOKENS (comments and whitespace do not count),
;;;; the comparison the history machinery already uses. An anonymous form
;;;; (form(n)) has a POSITION, not an identity: changes among them are
;;;; reported, not merged. Literate-managed files are refused — their
;;;; source is the .xhtml. Uncommitted work is shared by SNAPSHOT: `git stash
;;;; create', a commit object no ref points at, resolvable by every session.

(defpackage #:changeset
  (:use #:cl)
  (:export #:changeset #:render #:merge-plan #:apply-plan #:snapshot #:plan-summary
           #:message #:expand #:receive #:plan-rollup))

(in-package #:changeset)

(defun %ordinal-p (pointer)
  "True for form(n): a position, not an identity."
  (and (> (length pointer) 6) (string= "form(" pointer :end2 5)
       (every #'digit-char-p (subseq pointer 5 (1- (length pointer))))))

(defun %definitions (text)
  "((POINTER START END TOKENS-MD5 TEXT-MD5) …) for TEXT's top-level forms, in
   order. TOKENS-MD5 decides a merge (comments and whitespace do not
   count); TEXT-MD5 lets a receiver check a COPY byte for byte."
  (with-standard-io-syntax
    (let ((*print-readably* nil))
      (loop for f in (rev-uri:scan-forms text)
            for p in (rev-uri:form-pointers text)
            collect (let ((def (subseq text (getf f :start) (getf f :end))))
                      (list p (getf f :start) (getf f :end)
                            (rev-uri::%md5 (prin1-to-string (rev-uri::%tokens def)))
                            (rev-uri::%md5 def)))))))

(defun %text-at (repo commit path)
  "PATH's text at COMMIT, or NIL when the commit lacks it."
  (handler-case (rev-uri::file-text repo commit path) (rev-uri:rev-error () nil)))

(defun %lisp-p (path) (let ((n (length path))) (and (> n 5) (string= ".lisp" path :start2 (- n 5)))))

;;; ---------------------------------------------------------------------------
;;; The changeset

(defun changeset (base theirs &key (repo "cl-xml-vocabularies") paths)
  "The definitions that changed between commits BASE and THEIRS (any
   abbreviation), as a list of plists — :kind :changed / :added / :removed
   (a named definition), :anonymous (anonymous forms of a file differ — not
   mergeable by identity), :file (a non-Lisp file changed) — each with
   :file, and :pointer for a definition, :anchor for an added one (the named
   definition before it in THEIRS, NIL at the top). PATHS restricts it."
  (let* ((b (rev-uri::canonical-commit repo base))
         (th (rev-uri::canonical-commit repo theirs))
         (clone (rev-uri::repo-clone repo))
         (files (remove "" (uiop:split-string (apply #'rev-uri::git clone "diff" "--name-only" b th "--" paths)
                                              :separator (string #\Newline))
                        :test #'string=))
         (changes '()))
    (dolist (f files)
      (if (not (%lisp-p f))
          (push (list :kind :file :file f) changes)
          (let* ((bt (%text-at repo b f)) (tt (%text-at repo th f))
                 (bd (and bt (%definitions bt))) (td (and tt (%definitions tt))))
            (flet ((named (ds) (remove-if (lambda (d) (%ordinal-p (first d))) ds))
                   (find-p (p ds) (find p ds :key #'first :test #'string=)))
              (loop for d in (named td)
                    for old = (find-p (first d) bd)
                    do (cond ((null old)
                              (push (list :kind :added :file f :pointer (first d)
                                          :anchor (let ((i (position d td)))
                                                    (loop for j from (1- i) downto 0
                                                          for q = (first (nth j td))
                                                          unless (%ordinal-p q) return q))
                                          :theirs-digest (list (fourth d) (fifth d)))
                                    changes))
                             ((not (equal (fourth old) (fourth d)))
                              (push (list :kind :changed :file f :pointer (first d)
                                          :base-digest (list (fourth old) (fifth old))
                                          :theirs-digest (list (fourth d) (fifth d)))
                                    changes))))
              (dolist (d (named bd))
                (unless (find-p (first d) td)
                  (push (list :kind :removed :file f :pointer (first d)
                              :base-digest (list (fourth d) (fifth d)))
                        changes)))
              (unless (equal (sort (mapcar #'fourth (remove-if-not (lambda (d) (%ordinal-p (first d))) bd)) #'string<)
                             (sort (mapcar #'fourth (remove-if-not (lambda (d) (%ordinal-p (first d))) td)) #'string<))
                (push (list :kind :anonymous :file f) changes))))))
    (values (nreverse changes) b th)))

(defun %attr (s)
  (with-output-to-string (o)
    (loop for c across s
          do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
                   (#\" (write-string "&quot;" o)) (t (write-char c o))))))

(defun %rev (repo commit file pointer)
  ;; the project's one minting rule (CL-XML-VOCABULARIES/IRI, 4b56265e):
  ;; until 2026-10-04 a copy of its encoder, applied to the pointer only
  (if pointer
      (cl-xml-vocabularies/iri:definition-iri file pointer :repo repo :revision commit)
      (cl-xml-vocabularies/iri:file-iri file :repo repo :revision commit)))

(defun render (changes base theirs &key (repo "cl-xml-vocabularies"))
  "CHANGES (CHANGESET's) as an XLink linkbase: one extended link per change,
   locators the commit-pinned revision URIs — the message a session sends."
  (with-output-to-string (o)
    (format o "<?xml version=\"1.0\" encoding=\"utf-8\"?>~%<changeset xmlns=\"urn:cl-xml-vocabularies:changeset\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" repo=\"~a\" base=\"~a\" theirs=\"~a\">~%"
            repo base theirs)
    (dolist (c changes)
      (let ((kind (string-downcase (getf c :kind))) (f (getf c :file)) (p (getf c :pointer)))
        (format o "  <change xlink:type=\"extended\" kind=\"~a\" file=\"~a\"~@[ pointer=\"~a\"~]>~%" kind (%attr f) (and p (%attr p)))
        ;; each locator carries its definition's digests — tokens (what a
        ;; merge decides by) and text (byte for byte) — so a receiver WITHOUT
        ;; the commit object can still check a copy it was sent
        (unless (eq (getf c :kind) :added)
          (format o "    <base xlink:type=\"locator\" xlink:label=\"base\" xlink:href=\"~a\"~@[ tokens=\"~a\"~]~@[ text=\"~a\"~]/>~%"
                  (%attr (%rev repo base f p)) (first (getf c :base-digest)) (second (getf c :base-digest))))
        (unless (eq (getf c :kind) :removed)
          (format o "    <theirs xlink:type=\"locator\" xlink:label=\"theirs\" xlink:href=\"~a\"~@[ tokens=\"~a\"~]~@[ text=\"~a\"~]/>~%"
                  (%attr (%rev repo theirs f p)) (first (getf c :theirs-digest)) (second (getf c :theirs-digest))))
        (when (getf c :anchor)
          (format o "    <after xlink:type=\"locator\" xlink:label=\"after\" xlink:href=\"~a\"/>~%" (%attr (%rev repo theirs f (getf c :anchor)))))
        (case (getf c :kind)
          ((:changed :anonymous :file) (format o "    <arc xlink:type=\"arc\" xlink:from=\"theirs\" xlink:to=\"base\" xlink:arcrole=\"urn:cl-xml-vocabularies:changeset:supersedes\"/>~%"))
          (:added (format o "    <arc xlink:type=\"arc\" xlink:from=\"theirs\" xlink:to=\"~:[theirs~;after~]\" xlink:arcrole=\"urn:cl-xml-vocabularies:changeset:~:[adds~;follows~]\"/>~%"
                          (getf c :anchor) (getf c :anchor)))
          (:removed (format o "    <arc xlink:type=\"arc\" xlink:from=\"base\" xlink:to=\"base\" xlink:arcrole=\"urn:cl-xml-vocabularies:changeset:removes\"/>~%")))
        (format o "  </change>~%")))
    (format o "</changeset>~%")))

;;; ---------------------------------------------------------------------------
;;; The merge plan: three ways, per definition, against a worktree

(defun %def (pointer text)
  (and text (find pointer (%definitions text) :key #'first :test #'string=)))

(defun merge-plan (changes base theirs target &key (repo "cl-xml-vocabularies") message)
  "Each change of CHANGES (base → theirs) decided against the worktree
   TARGET (a directory): plists :action (:take :already :conflict :note
   :refused), :why, :in-message, and the change. Tokens decide: a
   definition ours left as base takes theirs; one already equal to theirs is
   :already; one both changed is a :conflict.
   MESSAGE: the changes a sender SENT, when CHANGES were re-derived from the
   receiver's merge base — each step is then :in-message T only when its
   (file, pointer) is one the message names; the rest are INCIDENTAL (the
   trial's 16 takes mixed the message's 7 with 9 others, indistinguishably).
   Without MESSAGE every step is the message's."
  (let ((target (uiop:ensure-directory-pathname target))
        (sent (and message (mapcar (lambda (m) (cons (getf m :file) (getf m :pointer))) message))))
    (loop for c in changes
          collect
          (let* ((f (getf c :file)) (p (getf c :pointer))
                 (ours-path (merge-pathnames f target))
                 (ours (and (probe-file ours-path) (uiop:read-file-string ours-path)))
                 (bt (%text-at repo base f)) (tt (%text-at repo theirs f))
                 (b (and p (%def p bt))) (th (and p (%def p tt))) (o (and p (%def p ours))))
            (append
             (list :in-message (or (null message) (and (member (cons f p) sent :test #'equal) t)))
             (cond
               ((member (getf c :kind) '(:file :anonymous))
                (list :action :note :why (if (eq (getf c :kind) :file) "not Lisp: merge the file by hand"
                                             "anonymous forms changed: a position, not an identity")))
               ((probe-file (make-pathname :type "xhtml" :defaults ours-path))
                (list :action :refused :why "literate-managed: its source is the .xhtml"))
               (t (ecase (getf c :kind)
                    (:changed (cond ((null o) (list :action :conflict :why "ours has no such definition"))
                                    ((equal (fourth o) (fourth th)) (list :action :already :why "ours equals theirs"))
                                    ((equal (fourth o) (fourth b)) (list :action :take :why "only theirs changed it"))
                                    (t (list :action :conflict :why "both changed it"))))
                    (:added (cond ((null o) (list :action :take :why "new in theirs"))
                                  ((equal (fourth o) (fourth th)) (list :action :already :why "ours has it already"))
                                  (t (list :action :conflict :why "both added it, differently"))))
                    (:removed (cond ((null o) (list :action :already :why "ours has removed it too"))
                                    ((equal (fourth o) (fourth b)) (list :action :take :why "only theirs removed it"))
                                    (t (list :action :conflict :why "theirs removed it, ours changed it")))))))
             c)))))

(defun plan-summary (plan)
  "((ACTION . COUNT) …) of PLAN."
  (let ((counts '()))
    (dolist (s plan) (incf (getf counts (getf s :action) 0)))
    (loop for (k v) on counts by #'cddr collect (cons k v))))

(defun plan-rollup (plan)
  "PLAN in one line, the first thing a receiver wants (asked for in the
   literate session's trial): `in-message: 6 take, 1 conflict; incidental:
   9 take' — actions counted separately for the message's steps and the
   incidental ones, in a fixed order."
  (flet ((counts (steps)
           (let ((parts (loop for a in '(:take :already :conflict :refused :note)
                              for n = (count a steps :key (lambda (s) (getf s :action)))
                              when (plusp n) collect (format nil "~d ~(~a~)" n a))))
             (if parts (format nil "~{~a~^, ~}" parts) "none"))))
    (format nil "in-message: ~a; incidental: ~a"
            (counts (remove-if-not (lambda (s) (getf s :in-message)) plan))
            (counts (remove-if (lambda (s) (getf s :in-message)) plan)))))

(defun message (base theirs &key (repo "cl-xml-vocabularies") paths)
  "The COMPACT message for the changeset BASE → THEIRS over PATHS: the two
   commits (full), the paths, and the md5 of the full rendered linkbase —
   a few hundred bytes. The receiver EXPANDs it and must arrive at the same
   digest, so no entry travels abbreviated and none can be unverifiable
   (the trial's five abbreviated entries were)."
  (multiple-value-bind (changes b th) (changeset base theirs :repo repo :paths paths)
    (format nil "<changeset-ref xmlns=\"urn:cl-xml-vocabularies:changeset\" repo=\"~a\" base=\"~a\" theirs=\"~a\" digest=\"~a\">~{<path>~a</path>~}</changeset-ref>"
            (%attr repo) b th (rev-uri::%md5 (render changes b th :repo repo)) (mapcar #'%attr paths))))

(defun expand (message-text)
  "The changeset a compact MESSAGE-TEXT names, regenerated from the shared
   object store and CHECKED: (values CHANGES BASE THEIRS PATHS REPO), or a
   REV-ERROR when the regenerated linkbase's md5 is not the message's
   digest — the receiver then has a different change set than the sender
   meant, and says so rather than planning it."
  (let* ((doc (cl-xml-vocabularies/dom:parse-xml (coerce message-text '(simple-array character (*)))))
         (root (find :element (cl-xml-vocabularies/dom:child-nodes doc) :key #'cl-xml-vocabularies/dom:node-type))
         (attr (lambda (n) (rev-uri::%xml-attribute root nil n)))
         (repo (funcall attr "repo")) (base (funcall attr "base")) (theirs (funcall attr "theirs"))
         (paths (loop for c in (cl-xml-vocabularies/dom:child-nodes root)
                      when (and (eq (cl-xml-vocabularies/dom:node-type c) :element)
                                (string= (cl-xml-vocabularies/dom:local-name c) "path"))
                        collect (cl-xml-vocabularies/dom:string-value c))))
    (multiple-value-bind (changes b th) (changeset base theirs :repo repo :paths paths)
      (let ((digest (rev-uri::%md5 (render changes b th :repo repo))))
        (unless (equal digest (funcall attr "digest"))
          (rev-uri::fail "changeset ~a..~a: the regenerated linkbase's digest ~a is not the message's ~a"
                         (subseq b 0 8) (subseq th 0 8) digest (funcall attr "digest")))
        (values changes b th paths repo)))))

(defun receive (message-text target)
  "What a receiver does with a compact MESSAGE-TEXT in its worktree TARGET:
   EXPAND it (verified), re-derive the changeset from TARGET's OWN merge
   base with theirs (the sender's base is advisory: a receiver behind it
   would read an intervening change as `both changed it'), and plan it with
   each step marked :in-message or incidental. Plans; never applies.
   (values PLAN MERGE-BASE MESSAGE-CHANGES)."
  (multiple-value-bind (sent b th paths repo) (expand message-text)
    (declare (ignore b))
    (let* ((dir (uiop:ensure-directory-pathname target))
           (mb (string-trim '(#\Newline) (rev-uri::git dir "merge-base" "HEAD" th))))
      (when (zerop (length mb)) (rev-uri::fail "~a has no merge base with ~a" (namestring dir) (subseq th 0 8)))
      (let ((changes (changeset mb th :repo repo :paths paths)))
        (values (merge-plan changes mb th dir :repo repo :message sent) mb sent)))))

(defun apply-plan (plan theirs target &key (repo "cl-xml-vocabularies"))
  "Carry out PLAN's :take steps in the worktree TARGET, by IDENTITY: a
   changed definition's form replaced by theirs' text, an added one inserted
   after its anchor (at the end when ours lacks the anchor), a removed one
   deleted. Each file re-scanned after each step; the step is VERIFIED — the
   pointer then names theirs' tokens (or nothing, for a removal) — or the
   file is left as it was and the step reported failed. (values APPLIED FAILED)."
  (let ((target (uiop:ensure-directory-pathname target)) (applied '()) (failed '()))
    (dolist (s plan)
      (when (eq (getf s :action) :take)
        (let* ((f (getf s :file)) (p (getf s :pointer))
               (path (merge-pathnames f target))
               (ours (if (probe-file path) (uiop:read-file-string path) ""))
               (tt (%text-at repo theirs f))
               (th (%def p tt))
               (new
                 (ecase (getf s :kind)
                   (:changed (let ((o (%def p ours)))
                               (concatenate 'string (subseq ours 0 (second o)) (subseq tt (second th) (third th))
                                            (subseq ours (third o)))))
                   (:added (let* ((a (and (getf s :anchor) (%def (getf s :anchor) ours)))
                                  (at (if a (third a) (length ours))))
                             (concatenate 'string (subseq ours 0 at) (format nil "~%~%") (subseq tt (second th) (third th))
                                          (subseq ours at))))
                   (:removed (let* ((o (%def p ours))
                                    (end (let ((e (third o))) (loop while (and (< e (length ours)) (char= (char ours e) #\Newline)) do (incf e)) e)))
                               (concatenate 'string (subseq ours 0 (second o)) (subseq ours end))))))
               (after (ignore-errors (%def p new)))
               (ok (if (eq (getf s :kind) :removed) (and (not after) (handler-case (progn (%definitions new) t) (error () nil)))
                       (and after (equal (fourth after) (fourth th))))))
          (if ok
              (progn (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
                       (write-string new out))
                     (push s applied))
              (push s failed)))))
    (values (nreverse applied) (nreverse failed))))

;;; ---------------------------------------------------------------------------
;;; Sharing uncommitted work

(defun snapshot (dir)
  "A commit of DIR's uncommitted changes to TRACKED files (`git stash
   create'): no ref moves, nothing is stashed, and every session sharing
   the object store can resolve rev:…@<sha>/… — NIL when there is nothing
   to snapshot. Untracked files are not in it."
  (let ((sha (string-trim '(#\Newline #\Space) (rev-uri::git (uiop:ensure-directory-pathname dir) "stash" "create"))))
    (and (plusp (length sha)) sha)))
