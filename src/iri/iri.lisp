;;;; src/iri/iri.lisp — ONE place an IRI is minted for a thing this project
;;;; names: a file, a definition in it, a section of a specification.
;;;;
;;;; WHY ONE PLACE. Measured 2026-10-04 (narrative iri-minting-2026-10, from
;;;; the SPARQL probe in typed-xml-id-2026-10): every RDF generator in the
;;;; tree minted its own names. The reltable wrote a definition as
;;;; rev:…/path#pointer, the citation graph as three LITERALS (an :inSite
;;;; pointer, an upcased :fromFunction, a %2A-encoded :siteFragment), the
;;;; ontology a section as :Fn31-19-3-5 where the reltable wrote
;;;; spec:fn-31#casting-to-union, and patterns.ttl a file as a literal path.
;;;; Across those sources a join by IRI found 0 of 999 sections and 0 of 7
;;;; files; only string surgery found any. With one minting function per
;;;; kind, a join is IRI equality.
;;;;
;;;; REFERENCES AND IRIs. A file or a definition is minted first as a
;;;; RELATIVE reference, project-relative:
;;;;   a file        <path>
;;;;   a definition  <path>#<pointer>
;;;; and an IRI is that reference resolved against a REVISION BASE,
;;;; rev:<repo>@<revision>/. Which to write depends on where it is written
;;;; (agreed with the reltable session, 2026-10-04):
;;;;   - a COMMITTED artefact writes the relative reference, and its reader
;;;;     supplies the base of the tree it is reading — as data/reltable.xml
;;;;     does with xml:base="../", and a Turtle file with `@base <../../>`
;;;;     read with rdf:read-turtle :base-iri. Read at a commit, the IRIs are
;;;;     that commit's; read from disk, the working tree's. Written absolute
;;;;     at @WORKTREE, a file read at an old commit would wrongly name today.
;;;;   - an output computed ON DEMAND (the citation graph, the complete
;;;;     reltable) writes absolute IRIs at the revision it was computed at —
;;;;     *REVISION*, WORKTREE by default: the only commit-free revision
;;;;     rev-uri resolves, so every IRI minted here dereferences.
;;;;   - a reference that deliberately names ANOTHER revision is absolute at
;;;;     that commit.
;;;; <pointer> is a revision-URI pointer (docs/design-revision-uris.md) in its
;;;; CANONICAL form — full package names — as the reltable and the citation
;;;; documents write it.
;;;;
;;;;   a section     spec:<key>#<anchor>
;;;; is absolute everywhere: a specification is not a revision of this tree.
;;;; <key> is the specification's key as spec-queries and the citation
;;;; documents spell it (fn-31, xslt-30, sparql-query).
;;;;
;;;; THE ENCODING is the reltable's (tools/reltable.lisp %IRI), canonical by
;;;; agreement: space and the controls, " | ^ < > \ { } `, % itself, and
;;;; [ ] (gen-delims an xpointer() predicate carries) are percent-encoded;
;;;; everything else is KEPT, non-ASCII included (an IRI, RFC 3987 — not
;;;; fn:iri-to-uri, which encodes non-ASCII as UTF-8 and so diverges on any
;;;; non-ASCII pointer). Nothing it keeps is illegal in a Turtle IRIREF, so
;;;; a minted IRI or reference can be written <…> as it stands.
;;;;
;;;; No dependencies, on purpose: src/spec-cohesion depends on nothing, and
;;;; it mints section and citation IRIs.

(defpackage #:cl-xml-vocabularies/iri
  (:use #:cl)
  ;; no global nickname: readers take IRI as a package-local nickname
  (:export #:encode #:file-ref #:definition-ref #:revision-base
           #:file-iri #:definition-iri #:spec-iri #:*revision* #:*repo*))

(in-package #:cl-xml-vocabularies/iri)

(defvar *repo* "cl-xml-vocabularies")

(defvar *revision* "WORKTREE"
  "The revision an ABSOLUTE file or definition IRI is minted at when none is
   given: WORKTREE, the tree as it now is — for outputs computed on demand.
   Bind it to a commit to mint IRIs at that commit. Committed artefacts write
   references instead (FILE-REF, DEFINITION-REF).")

(defun encode (s)
  "S as an IRI component: space, controls (and DEL), \" | ^ < > \\ { } `, %
   and [ ] percent-encoded; every other character — non-ASCII included —
   kept."
  (with-output-to-string (o)
    (loop for c across s
          do (if (or (char<= c #\Space) (char= c (code-char 127)) (find c "\"|^<>\\{}`%[]"))
                 (format o "%~2,'0X" (char-code c))
                 (write-char c o)))))

(defun file-ref (path)
  "The relative reference of the file at project-relative PATH."
  (encode path))

(defun definition-ref (path pointer)
  "The relative reference of the definition POINTER (a canonical
   revision-URI pointer) in the file at project-relative PATH."
  (format nil "~a#~a" (file-ref path) (encode pointer)))

(defun revision-base (&key (repo *repo*) (revision *revision*))
  "rev:<repo>@<revision>/ — the base a project-relative reference resolves
   against, for the tree at REVISION."
  (format nil "rev:~a@~a/" repo revision))

(defun file-iri (path &key (repo *repo*) (revision *revision*))
  "The IRI of the file at PATH, at REVISION."
  (concatenate 'string (revision-base :repo repo :revision revision) (file-ref path)))

(defun definition-iri (path pointer &key (repo *repo*) (revision *revision*))
  "The IRI of the definition POINTER in the file at PATH, at REVISION."
  (concatenate 'string (revision-base :repo repo :revision revision) (definition-ref path pointer)))

(defun spec-iri (key anchor)
  "The IRI of the place ANCHOR in the specification whose key is KEY (a
   string or a keyword: :fn-31 and \"fn-31\" mint the same IRI)."
  (format nil "spec:~a#~a"
          (if (symbolp key) (string-downcase (symbol-name key)) key)
          (encode anchor)))
