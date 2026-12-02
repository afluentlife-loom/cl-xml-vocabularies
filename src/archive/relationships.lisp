;;;; relationships.lisp — OPC/OPF relationships.
;;;;
;;;; Relationships in Open Packaging Conventions live in XML files
;;;; alongside the parts they describe:
;;;;
;;;;   /_rels/.rels                    package-level: points to the main
;;;;                                   document part, core properties, etc.
;;;;   /word/_rels/document.xml.rels   per-part: styles, numbering, theme,
;;;;                                   hyperlinks, images referenced by
;;;;                                   /word/document.xml.
;;;;
;;;; Each .rels file is a <Relationships> element containing
;;;; <Relationship Id="..." Type="..." Target="..." TargetMode="..."/>
;;;; children. Callers address individual relationships by Id (most
;;;; often — `r:id="rId5"` in content parts) or filter by Type.
;;;;
;;;; Storage choice: struct per relationship; two hash tables per part
;;;; (by-id and by-type), lazily built when a part's relationships are
;;;; first accessed. Lookup is then O(1) by id, O(k) by type where k
;;;; is the number of relationships of that type (usually 1).
;;;;
;;;; Target path handling: we store the Target attribute exactly as
;;;; it appears in the .rels file (relative to the source part's
;;;; directory, or to the package root for /_rels/.rels). Callers who
;;;; need the absolute package path call RESOLVE-RELATIONSHIP-TARGET,
;;;; which handles the relative-to-absolute expansion. Storing raw
;;;; preserves round-trip fidelity; resolving on demand gives the
;;;; ergonomic absolute path when it's wanted.

(in-package #:cl-xml-vocabularies/archive)

;;; -------------------------------------------------------------------
;;; The relationship record
;;; -------------------------------------------------------------------

(defstruct opc-relationship
  "One <Relationship/> entry from a .rels file.

   - ID is the opaque string by which content parts reference this
     relationship (e.g. the rId5 in `<w:hyperlink r:id=\"rId5\">`).
   - TYPE is a URI string identifying the relationship's semantic role
     (officeDocument, hyperlink, styles, theme, image, etc.).
   - TARGET is the path as it appears on disk — relative to the source
     part's directory for per-part .rels, relative to the package root
     for /_rels/.rels. Not pre-resolved; use RESOLVE-RELATIONSHIP-TARGET.
   - TARGET-MODE is :internal (default, the target is another part)
     or :external (the target is a URL outside the package, typical
     for hyperlinks).
   - SOURCE-PART is the leading-slash part path whose relationships
     this belongs to. For package-level relationships, the special
     value \"/\" indicates the package root. Needed for relative-path
     resolution since the base depends on where the .rels file sits."
  (id ""            :type string :read-only t)
  (type ""          :type string :read-only t)
  (target ""        :type string :read-only t)
  (target-mode :internal         :read-only t)
  (source-part "/"  :type string :read-only t))

;;; -------------------------------------------------------------------
;;; The per-part relationships record
;;; -------------------------------------------------------------------

(defstruct opc-relationships
  "The relationships belonging to one part (or the package root). Two
   hash tables for the two lookup shapes; both populated when the
   .rels file is first parsed. An empty instance (both tables empty)
   is a valid result — many parts have no .rels file.

   SOURCE-PART is the leading-slash part path these relationships
   describe — the same value each contained opc-relationship carries.
   BY-ID is a hash-table keyed on rel-id string. BY-TYPE is a
   hash-table keyed on type-URI string with list-of-relationships
   values."
  (source-part "/"   :type string)
  (by-id (make-hash-table :test 'equal))
  (by-type (make-hash-table :test 'equal)))

;;; -------------------------------------------------------------------
;;; Parsing
;;; -------------------------------------------------------------------

(defparameter +opc-rels-namespace+
  "http://schemas.openxmlformats.org/package/2006/relationships"
  "The XML namespace for Relationship and Relationships elements in
   OPC .rels files. Same for both per-part and package-level rels.")

(defun parse-relationships-document (rels-doc source-part)
  "Parse a .rels file's FXML DOM into an opc-relationships struct.
   SOURCE-PART is the leading-slash part path whose relationships
   these are (or \"/\" for package-level)."
  (let ((rels (make-opc-relationships :source-part source-part)))
    (dolist (node (nav:child-nodes (nav:document-element rels-doc)))
      (when (and (eq (nav:node-type node) :element)
                 (equal (nav:namespace-uri node) +opc-rels-namespace+)
                 (equal (nav:local-name node) "Relationship"))
        (let ((rel (parse-one-relationship node source-part)))
          (index-relationship rels rel))))
    rels))

(defun parse-one-relationship (element source-part)
  "Build an opc-relationship from a single <Relationship/> element."
  (let* ((attrs (nav:attributes element))
         (id     (attr-value attrs "Id"))
         (type   (attr-value attrs "Type"))
         (target (attr-value attrs "Target"))
         (tmode  (attr-value attrs "TargetMode")))
    (make-opc-relationship
      :id (or id "")
      :type (or type "")
      :target (or target "")
      :target-mode (if (and tmode (string-equal tmode "External"))
                       :external
                       :internal)
      :source-part source-part)))

(defun attr-value (attrs local-name)
  "Pull the value of an attribute by local name from an alist or list
   of attribute-nodes. Relationship attributes are not namespaced in
   the .rels XML (the Relationship element is in the rels namespace,
   but its own attributes use the null namespace), so local-name
   matching is sufficient."
  (dolist (a attrs)
    (cond
      ;; alist form: (name-string . value)
      ((and (consp a) (stringp (car a))
            (equal (car a) local-name))
       (return-from attr-value (cdr a)))
      ;; node form: attribute node
      ((and (nav:node-p a)
            (equal (nav:local-name a) local-name))
       (return-from attr-value (nav:string-value a))))))

(defun index-relationship (rels relationship)
  "Add RELATIONSHIP to RELS' by-id and by-type indexes."
  (let ((id   (opc-relationship-id relationship))
        (type (opc-relationship-type relationship)))
    (setf (gethash id (opc-relationships-by-id rels)) relationship)
    (push relationship (gethash type (opc-relationships-by-type rels)))))

;;; -------------------------------------------------------------------
;;; Resolving the path of a .rels file from a part name
;;; -------------------------------------------------------------------

(defun rels-path-for-part (part-name)
  "Return the archive path of the .rels file for PART-NAME, or the
   package-level rels path if PART-NAME is \"/\" (the package root).

     /word/document.xml  → /word/_rels/document.xml.rels
     /                   → /_rels/.rels

   The path is returned with a leading slash, consistent with the
   parts-cache keying convention."
  (cond
    ((or (equal part-name "/")
         (equal part-name ""))
     "/_rels/.rels")
    (t
     (let* ((last-slash (position #\/ part-name :from-end t))
            (dir (subseq part-name 0 (or last-slash 0)))
            (file (subseq part-name (1+ (or last-slash -1)))))
       (concatenate 'string dir "/_rels/" file ".rels")))))

;;; -------------------------------------------------------------------
;;; Lazy loading + caching
;;; -------------------------------------------------------------------
;;; The opc-package's relationships-cache hash table is keyed on
;;; source-part (same canonical form as parts-cache: leading-slash
;;; for real parts, the string "/" for package-level). First lookup
;;; resolves the .rels path, reads it through the part-cache (so the
;;; .rels DOM is itself cached), parses it, stores the resulting
;;; opc-relationships. Subsequent lookups hit the cache directly.

(defgeneric relationships (package source)
  (:documentation "Return the opc-relationships for SOURCE in PACKAGE.
    SOURCE is either:

      a part name string (leading slash optional) — the per-part .rels
        are returned;

      the string \"/\" or :package — the package-level /_rels/.rels
        are returned.

    A part with no .rels file returns an empty opc-relationships struct,
    not an error. Callers should treat an empty struct as the
    unambiguous 'no relationships here' answer."))

(defmethod relationships ((pkg archive-xml-package) source)
  (let* ((key (canonical-relationships-key source))
         (cache (%relationships-cache pkg))
         (cached (gethash key cache)))
    (or cached
        (setf (gethash key cache) (load-relationships pkg key)))))

(defun canonical-relationships-key (source)
  "Normalise SOURCE to the canonical form used as relationships-cache
   key. :package → \"/\"; bare part-name → leading-slash form."
  (cond
    ((eq source :package) "/")
    ((or (equal source "/") (equal source "")) "/")
    (t (normalise-part-name source))))

(defun load-relationships (pkg source-part-key)
  "Fetch and parse the .rels file for SOURCE-PART-KEY. Returns an
   opc-relationships (empty if no .rels file exists for this source)."
  (let* ((rels-path (rels-path-for-part source-part-key))
         ;; Use part — which already caches — to read the .rels DOM.
         ;; The .rels file itself is a part of the archive; caching it
         ;; in parts-cache means two callers (one asking for
         ;; relationships, one happening to request the .rels DOM as
         ;; its own part) share one parse.
         (rels-doc (handler-case (part pkg rels-path)
                     (part-not-found () nil))))
    (if rels-doc
        (parse-relationships-document rels-doc source-part-key)
        ;; Empty struct for the no-.rels-file case.
        (make-opc-relationships :source-part source-part-key))))

;;; -------------------------------------------------------------------
;;; Public lookups
;;; -------------------------------------------------------------------

(defgeneric relationship-by-id (package source relationship-id)
  (:documentation "Return the single opc-relationship with the given
    ID within SOURCE's relationships (see RELATIONSHIPS for SOURCE
    conventions). Returns NIL if no relationship with that ID exists.
    Callers decide whether missing-ID is an error in their context."))

(defmethod relationship-by-id ((pkg archive-xml-package) source rel-id)
  (let ((rels (relationships pkg source)))
    (gethash rel-id (opc-relationships-by-id rels))))

(defgeneric relationships-by-type (package source type-uri)
  (:documentation "Return the list of opc-relationships whose Type
    matches TYPE-URI within SOURCE's relationships. NIL if none.
    TYPE-URI is compared as a full URI string."))

(defmethod relationships-by-type ((pkg archive-xml-package) source type-uri)
  (let ((rels (relationships pkg source)))
    (gethash type-uri (opc-relationships-by-type rels))))

;;; -------------------------------------------------------------------
;;; Target resolution
;;; -------------------------------------------------------------------

(defun resolve-relationship-target (relationship)
  "Return the absolute package path of RELATIONSHIP's target — the
   leading-slash form appropriate for passing to PART. Applies only
   when TARGET-MODE is :internal; :external targets are URLs and
   returned unchanged.

   Resolution rules:
     - Absolute target (leading slash): use as-is.
     - Relative target: resolve against the source part's directory,
       or the package root for package-level relationships.

   Example. Source /word/document.xml, Target 'styles.xml'
     → resolved as /word/styles.xml.
   Example. Source /_rels/.rels (package-level), Target 'word/document.xml'
     → resolved as /word/document.xml.
   Example. Source /word/document.xml, Target '/docProps/core.xml'
     → resolved as /docProps/core.xml (already absolute).
   Example. Source /word/document.xml, Target 'https://example.com'
     with TargetMode='External'
     → returned as-is, 'https://example.com'."
  (let ((target (opc-relationship-target relationship)))
    (cond
      ((eq (opc-relationship-target-mode relationship) :external)
       target)
      ((and (> (length target) 0) (char= (char target 0) #\/))
       target)
      (t
       (resolve-relative-target target
                                (opc-relationship-source-part relationship))))))

(defun resolve-relative-target (target source-part)
  "Resolve TARGET (a relative path) against the directory of
   SOURCE-PART. If SOURCE-PART is '/' (package root), the target is
   anchored at package root. Handles .. and . segments by walking
   the path stepwise."
  (let* ((anchor-dir (if (or (equal source-part "/")
                             (equal source-part ""))
                         "/"
                         (let ((last-slash (position #\/ source-part
                                                     :from-end t)))
                           (if last-slash
                               (subseq source-part 0 (1+ last-slash))
                               "/"))))
         (combined (concatenate 'string anchor-dir target)))
    (normalise-path combined)))

(defun normalise-path (path)
  "Collapse '.' and '..' segments in PATH, preserving leading slash.
   Pure string manipulation; no I/O."
  (let* ((segments (split-on-slash path))
         (normalised '()))
    (dolist (seg segments)
      (cond
        ((or (equal seg "") (equal seg ".")))    ; drop
        ((equal seg "..")
         (when normalised (pop normalised)))
        (t (push seg normalised))))
    (concatenate 'string "/"
                 (format nil "~{~A~^/~}" (nreverse normalised)))))

(defun split-on-slash (path)
  "Return PATH split on #\\/ into a list of segments. Leading /
   produces an empty first element which subsequent normalisation
   drops."
  (loop with start = 0
        for i from 0 below (length path)
        when (char= (char path i) #\/)
          collect (subseq path start i) into parts
          and do (setf start (1+ i))
        finally (return (append parts (list (subseq path start))))))
