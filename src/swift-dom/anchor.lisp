;;;; anchor.lisp — a durable address for a Swift declaration.
;;;;
;;;; THE RULE, and the only one: an anchor names something the COMPILER
;;;; refuses to let you declare twice. Not a NodeID, which is minted per
;;;; editor instance and renumbered by a reopen; and not an XPath over the
;;;; code DOM, which is a containment query over one parse — a position, not
;;;; an identity, the same objection that makes rev-uri's `form(n)'
;;;; unmergeable in changeset.
;;;;
;;;; Every scheme here was FALSIFIED against `swiftc -typecheck' (Swift
;;;; 6.3.3) before it was admitted, rather than reasoned about; the probes
;;;; and their verdicts are in narrative review-layer-anchoring-2026-10.
;;;; Four of those verdicts shaped the design:
;;;;
;;;;   - `extension' gets NO SCHEME. Two `extension F' blocks are ACCEPTED,
;;;;     so an extension has no identity of its own. But a member duplicated
;;;;     ACROSS two extensions of one type is REJECTED — so member identity
;;;;     binds to the TYPE, and an anchor is keyed on the type path, never on
;;;;     the extension that happens to hold the member. `extension
;;;;     Counter.Inner' and a `struct Inner' nested in `struct Counter'
;;;;     therefore normalise to ONE owner, `Counter.Inner'.
;;;;   - A CONFORMANCE is unique (`extension F: P' twice is REJECTED), so
;;;;     conformance() is the one extension-shaped scheme there is.
;;;;   - ARGUMENT LABELS ALONE ARE NOT A SUFFICIENT KEY: Swift overloads on
;;;;     return type (`f() -> Int' beside `f() -> String' is ACCEPTED). So a
;;;;     bare func() anchor can be ambiguous, and ambiguity is REFUSED,
;;;;     naming every candidate — never silently resolved to the first.
;;;;   - A SHADOWED LOCAL IS ACCEPTED, so locals are not identities at all.
;;;;     local() is relative to its enclosing unique declaration, and is
;;;;     offered as a best effort that may refuse as ambiguous.
;;;;
;;;; RESOLUTION IS DEFINED AS MINTING. RESOLVE-ANCHOR is "the one element
;;;; whose ANCHOR-OF equals this pointer", not a second traversal that reads
;;;; the pointer back. So the two cannot disagree, the round trip is true by
;;;; construction rather than by test, and ambiguity is DETECTED where a
;;;; reader would have had to guess. It costs one pass over the elements.
;;;;
;;;; Parts fall back LEFT TO RIGHT, the XPointer Framework's rule (§3.3) and
;;;; the one rev-uri already uses: `#func(C.bump())lines(12-18)' means "the
;;;; declaration, or failing that those lines". The parts splitter here must
;;;; agree with rev-uri's %PARTS; when rev-uri moves to src/ that agreement
;;;; is worth asserting as a fixpoint rather than assumed.

(in-package #:cl-xml-vocabularies/swift-dom)

(define-condition anchor-refused (error)
  ((reason :initarg :reason :reader refusal-reason)
   (message :initarg :message :reader refusal-message))
  (:report (lambda (c s)
             (format s "anchor refused (~(~A~)): ~A"
                     (refusal-reason c) (refusal-message c)))))

(defun anchor-refuse (reason fmt &rest args)
  "REASON is one of :unparsable :no-scheme :unresolved :ambiguous
   :not-anchorable — a CLOSED set, asserted by the suite, as
   *CONVERSION-REASONS* is for the coercion kernel."
  (error 'anchor-refused :reason reason :message (apply #'format nil fmt args)))

(defparameter +anchor-reasons+
  '(:unparsable :no-scheme :unresolved :ambiguous :not-anchorable)
  "Every REASON ANCHOR-REFUSE can carry. TOTAL: a refusal outside this set
   is a bug here, and the suite asserts the set is exactly what the code
   produces.")

(defparameter +anchor-schemes+
  '("anchor" "type" "func" "property" "case" "conformance" "operator" "local" "lines")
  "The dispatch set: a part whose scheme is not one of these is not an
   anchor. `module' is reserved — this system reads one file at a time and
   has no module to name. `anchor' is FIRST because that is the order a
   layered pointer is written in and the order §3.3 resolution tries it:
   the explicit marker, then the derived scheme, then a line range.")

(defparameter +type-tags+ '("struct" "class" "enum" "actor" "protocol")
  "Tags whose @name is a scope-unique type name. A duplicate of any of them
   is `invalid redeclaration' — measured.")

(defparameter +callable-tags+ '("func" "init" "subscript" "deinit")
  "Tags keyed by name + argument labels. Overloading is legal, so these are
   the only tags whose anchor can need a disambiguator.")

;;; ---------------------------------------------------------------------------
;;; The owner path

(defun %anchor-owner (s i)
  "The dotted TYPE path enclosing element I, and the index of the enclosing
   callable when I is local to one.

   Returns (values PATH NIL) for a declaration at type or file scope — PATH
   is \"\" at file scope — or (values NIL FUNC-INDEX) when a callable
   ancestor is reached first, because nothing inside a function body has an
   identity the compiler enforces.

   An `extension' ancestor contributes its EXTENDED TYPE, already dotted as
   written (`Counter.Inner'), which is what makes a member of an extension
   and a member of the type itself normalise to one owner. A `case' element
   is an unnamed wrapper around its case-elements and contributes nothing."
  (let ((parts '()))
    (loop for q = (elt-parent s i) then (elt-parent s q)
          while (and q (>= q 0))
          do (let ((tag (elt-tag s q)))
               (cond
                 ((member tag +type-tags+ :test #'string=)
                  (push (elt-attr s q "name") parts))
                 ((string= tag "extension")
                  ;; as written, so `Counter.Inner' splits into its steps
                  (dolist (p (reverse (uiop:split-string (or (elt-attr s q "name") "")
                                                         :separator ".")))
                    (push p parts)))
                 ((member tag +callable-tags+ :test #'string=)
                  (return-from %anchor-owner (values nil q))))))
    ;; NO NREVERSE. Walking UP and pushing already yields outermost-first,
    ;; and reversing it again spelled a nested member backwards —
    ;; `property(Inner.Counter.depth)'. It read correctly for every
    ;; one-level owner, which is most of them, so the fixture's nested type
    ;; is what caught it.
    (values (format nil "~{~A~^.~}" parts) nil)))

(defun %qualify (owner name)
  (if (and owner (plusp (length owner)))
      (format nil "~A.~A" owner name)
      name))

;;; ---------------------------------------------------------------------------
;;; Signatures

(defun %anchor-parameter-clause (s i)
  "The index of element I's OWN functionParameterClause, or NIL.

   A `func' wraps it in a `signature'; an `init' and a `subscript' carry it
   directly. Only I's own children are searched, never descendants, so a
   nested closure's parameters are never mistaken for I's."
  (flet ((clause-among (parent)
           (find-if (lambda (c) (string= (elt-tag s c) "functionParameterClause"))
                    (elt-children s parent))))
    (let ((sig (find-if (lambda (c) (string= (elt-tag s c) "signature"))
                        (elt-children s i))))
      (or (and sig (clause-among sig)) (clause-among i)))))

(defun %anchor-labels (s i)
  "Element I's argument labels, as Swift's own `name(_:_:)' spelling writes
   them: each parameter's LABEL, or \"_\" where it has none. NIL when I
   takes no parameter clause at all."
  (let ((clause (%anchor-parameter-clause s i)))
    (when clause
      (let ((params (find-if (lambda (c) (string= (elt-tag s c) "params"))
                             (elt-children s clause))))
        (when params
          (loop for p in (elt-children s params)
                when (string= (elt-tag s p) "param")
                  collect (or (elt-attr s p "label") "_")))))))

(defun %anchor-return-type (s i)
  "The name of element I's own return type, or NIL. The DISAMBIGUATOR for
   the one overload argument labels cannot separate."
  (let* ((sig (find-if (lambda (c) (string= (elt-tag s c) "signature"))
                       (elt-children s i)))
         (returns (find-if (lambda (c) (string= (elt-tag s c) "returns"))
                           (elt-children s (or sig i)))))
    (when returns
      (let ((ty (find-if (lambda (c) (string= (elt-tag s c) "type"))
                         (elt-children s returns))))
        (and ty (elt-attr s ty "name"))))))

(defun %declared-names (s i)
  "The names a `var' element declares. A `var a = 1, b = 2' declares TWO,
   and then the DECLARATION has no single identity even though each binding
   does — @name is their space-joined list, so this reads them apart rather
   than minting the nonsense `property(T.a b)'."
  (let ((name (elt-attr s i "name")))
    (if name (uiop:split-string name :separator " ") '())))

(defparameter +marker-attribute+ "ReviewAnchor"
  "The attached macro whose expansion makes an AUTHOR-CHOSEN id unique by
   making the compiler enforce it.

   The schemes above FIND identity in the language. This one MANUFACTURES
   it: the macro expands to a marker member on a shared type, so a
   duplicate id is `invalid redeclaration' — measured, as the rest were (a
   marker `static var' on one type in two extensions is REJECTED, two
   different ids ACCEPTED). The payoff is that it SURVIVES a rename, a move
   between files and a signature change, which no derived anchor can; the
   cost is a mark in the source, which is why it LAYERS OVER the derived
   table (Framework §3.3) rather than replacing it.")

(defun %marker-id (s i)
  "The id element I's marker attribute carries, or NIL.

   Read from I's OWN `attributes' child only, never by descent: an
   attribute on a PARAMETER (`@escaping') is a descendant of the function
   but belongs to the parameter, and %WITHIN would not stop at one because
   a parameter is not a declaration. Several attributes coexist on one
   declaration — `@available' beside this one — so the match is BY NAME.
   The DOM hands the literal over already extracted, as `string/@value',
   so nothing here parses a Swift string."
  (flet ((child (k tag)
           (find-if (lambda (c) (string= (elt-tag s c) tag)) (elt-children s k))))
    (let* ((block (child i "attributes"))
           (marker (and block
                        (find-if (lambda (c)
                                   (and (string= (elt-tag s c) "attribute")
                                        (equal (elt-attr s c "name") +marker-attribute+)))
                                 (elt-children s block))))
           (args (and marker (child marker "arguments")))
           (arg (and args (child args "argument")))
           (str (and arg (child arg "string")))
           (id (and str (elt-attr s str "value"))))
      (and id (plusp (length id)) id))))

;;; ---------------------------------------------------------------------------
;;; Minting

(defun anchor-of (s i &key disambiguate)
  "The anchor for element I of snapshot S, or NIL when I is not something
   the compiler keeps unique.

   With DISAMBIGUATE, a callable's anchor carries its return type —
   `func(C.describe() -> Int)' — which is what separates the one overload
   argument labels cannot. Minted WITHOUT it by default, because the short
   form is the human-meaningful one and is unambiguous for almost every
   declaration; ANCHOR-FOR adds it only where it is needed."
  (let ((tag (elt-tag s i)))
    (multiple-value-bind (owner fn) (%anchor-owner s i)
      (cond
        ;; Inside a callable: not an identity. Offered, clearly marked.
        (fn (let ((name (and (string= tag "var") (first (%declared-names s i)))))
              (and name (= 1 (length (%declared-names s i)))
                   (format nil "local(~A ~A)" (or (elt-attr s fn "name") "?") name))))
        ((member tag +type-tags+ :test #'string=)
         (format nil "type(~A)" (%qualify owner (elt-attr s i "name"))))
        ((string= tag "typealias")
         (format nil "type(~A)" (%qualify owner (elt-attr s i "name"))))
        ((member tag +callable-tags+ :test #'string=)
         (let ((labels (%anchor-labels s i))
               (ret (and disambiguate (%anchor-return-type s i))))
           (format nil "func(~A(~{~A:~})~@[ -> ~A~])"
                   (%qualify owner (elt-attr s i "name")) labels ret)))
        ((string= tag "var")
         (let ((names (%declared-names s i)))
           ;; One name or no anchor: see %DECLARED-NAMES.
           (when (= 1 (length names))
             (format nil "property(~A)" (%qualify owner (first names))))))
        ((string= tag "case-element")
         (format nil "case(~A)" (%qualify owner (elt-attr s i "name"))))
        ((string= tag "operator")
         (format nil "operator(~A)" (elt-attr s i "name")))
        ;; An extension itself has no identity; its CONFORMANCES do. One
        ;; extension may declare several, so this mints the first and
        ;; ANCHOR-CONFORMANCES gives them all.
        ((string= tag "extension")
         (first (anchor-conformances s i)))
        (t nil)))))

(defparameter +decl-tags+
  (append +type-tags+ +callable-tags+
          '("extension" "var" "typealias" "case" "case-element" "operator"
            "precedencegroup" "macro"))
  "Every tag that starts a declaration of its own — the boundary a search
   inside one declaration must not cross.")

(defun %within (s i tag)
  "Descendants of element I tagged TAG, not descending into a nested
   DECLARATION, so a nested type's own clause is never attributed to I.

   Searched by descent rather than by a fixed child path because the DOM
   interposes swift-syntax's COLLECTION nodes between a clause and its
   items — `inherits/inheritedTypeList/inherited', not `inherits/inherited',
   and `functionParameterClause/params/param'. That bit twice: once
   silently (`labels=[]' for a function that plainly has a label) and once
   visibly (no conformance minted at all). A path that names every wrapper
   level is a path that breaks on the next one."
  (let ((out '()))
    (labels ((walk (k)
               (dolist (c (elt-children s k))
                 (let ((ct (elt-tag s c)))
                   (cond ((string= ct tag) (push c out))
                         ((member ct +decl-tags+ :test #'string=)) ; boundary
                         (t (walk c)))))))
      (walk i))
    (nreverse out)))

(defun anchor-conformances (s i)
  "Every `conformance(Type: Protocol)' element I declares, in order. NIL for
   an extension that adds no conformance — which has no identity at all,
   since two such extensions of one type are legal."
  (when (string= (elt-tag s i) "extension")
    (let ((type (elt-attr s i "name")))
      (loop for inh in (%within s i "inherited")
            append (loop for ty in (elt-children s inh)
                         when (string= (elt-tag s ty) "type")
                           collect (format nil "conformance(~A: ~A)"
                                           type (elt-attr s ty "name")))))))

(defun anchor-index (s &key disambiguate)
  "An alist of (ANCHOR . INDEX) for every anchorable element of S, in
   document order. One pass; the basis of both ANCHOR-FOR and
   RESOLVE-ANCHOR, so neither can disagree with the other.

   A marked declaration contributes BOTH its `anchor(id)' and its derived
   anchor, because both must resolve — a stored pointer may name either,
   and which one answers is the signal ANCHOR-STALE-P reports."
  (loop for i below (snapshot-count s)
        for a = (anchor-of s i :disambiguate disambiguate)
        for marker = (%marker-id s i)
        when marker collect (cons (format nil "anchor(~A)" marker) i)
        when a collect (cons a i)
        ;; a multi-conformance extension contributes its others too
        when (and (not disambiguate) (string= (elt-tag s i) "extension"))
          append (loop for c in (rest (anchor-conformances s i)) collect (cons c i))))

(defun %derived-anchor (s i)
  "The DERIVED anchor to give out for I: the short form when it is already
   unique in S, the disambiguated form when that is what separates it, or
   NIL when neither does.

   It does not refuse. What a failure MEANS differs by caller — with a
   marker carrying the pointer an unresolvable derived tail is merely a
   tail not worth writing, and without one it is the whole address
   failing — so the refusing is ANCHOR-FOR's to do."
  (let ((short (anchor-of s i)))
    (when short
      (if (= 1 (count short (anchor-index s) :key #'car :test #'string=))
          short
          (let ((long (anchor-of s i :disambiguate t)))
            (and long
                 (= 1 (count long (anchor-index s :disambiguate t)
                             :key #'car :test #'string=))
                 long))))))

(defun anchor-for (s i)
  "The anchor to GIVE OUT for element I, LAYERED where it can be.

   A marked declaration gets both parts, marker first — `anchor(bump-fix)
   func(Counter.bump())' — which is the XPointer Framework's §3.3 shape and
   the one rev-uri already uses. The two layers fail in opposite
   directions, and that is the whole point of writing both: the marker
   survives a rename, a move and a signature change but not a deletion of
   itself; the derived part survives the marker being deleted but not a
   rename. Together they also SAY WHICH happened, because
   ANCHOR-STALE-P reports which part answered.

   An unmarked declaration gets the derived anchor alone, disambiguated if
   that is what separates it. A refusal means the file as it stands has no
   address for this node — and for the ambiguous case it names the fix,
   because marking it is the fix."
  (let ((marker (%marker-id s i)))
    (if marker
        (let* ((head (format nil "anchor(~A)" marker))
               (hits (count head (anchor-index s) :key #'car :test #'string=)))
          ;; A duplicate id does not compile, so seeing one here means the
          ;; file does not either. Say that rather than invent an order.
          (unless (= hits 1)
            (anchor-refuse :ambiguous
                           "~A names ~D declarations in this file; a duplicate id is ~
                            `invalid redeclaration' across the module, so this does ~
                            not compile"
                           head hits))
          (let ((tail (%derived-anchor s i)))
            (if tail (concatenate 'string head tail) head)))
        (let ((derived (%derived-anchor s i))
              (short (anchor-of s i)))
          (cond
            (derived derived)
            ((null short)
             (anchor-refuse :not-anchorable
                            "a ~A is not something the compiler keeps unique"
                            (elt-tag s i)))
            (t (anchor-refuse
                :ambiguous
                "~A names more than one declaration and its return type does not ~
                 separate them; mark it with @~A(\"an-id\") and the compiler will ~
                 keep that unique"
                short +marker-attribute+)))))))

;;; ---------------------------------------------------------------------------
;;; Parts, and resolution

(defun anchor-parts (pointer)
  "POINTER's parts as (SCHEME . DATA), left to right — the XPointer
   Framework's shape. Balanced parentheses inside DATA need no escaping,
   which is what lets a signature be written as it reads; `^(' `^)' and
   `^^' escape the rest. NIL when POINTER does not parse as parts at all."
  (let ((parts '()) (i 0) (n (length pointer)))
    (loop while (< i n)
          do (let ((open (position #\( pointer :start i)))
               (unless open (return-from anchor-parts nil))
               (let ((scheme (string-trim " " (subseq pointer i open)))
                     (depth 1) (j (1+ open)) (data (make-string-output-stream)))
                 (loop while (and (< j n) (plusp depth))
                       do (let ((c (char pointer j)))
                            (cond
                              ((and (char= c #\^) (< (1+ j) n)
                                    (member (char pointer (1+ j)) '(#\( #\) #\^)))
                               (write-char (char pointer (1+ j)) data) (incf j 2))
                              ((char= c #\() (incf depth) (write-char c data) (incf j))
                              ((char= c #\)) (decf depth)
                               (when (plusp depth) (write-char c data))
                               (incf j))
                              (t (write-char c data) (incf j)))))
                 (when (plusp depth) (return-from anchor-parts nil))
                 (when (zerop (length scheme)) (return-from anchor-parts nil))
                 (push (cons scheme (get-output-stream-string data)) parts)
                 (setf i j))))
    (nreverse parts)))

(defun anchor-pointer-p (pointer)
  "Is POINTER an anchor — parts, every scheme one of +ANCHOR-SCHEMES+? The
   shape test that tells an anchor from an XPath, as form-address tells a
   rev-uri pointer from one."
  (let ((parts (anchor-parts pointer)))
    (and parts
         (every (lambda (p) (member (car p) +anchor-schemes+ :test #'string=)) parts)
         parts)))

(defun %lines-span (s data)
  "The element span `lines(A-B)' covers, as (values FROM TO), or NIL."
  (let* ((dash (position #\- data))
         (a (parse-integer (if dash (subseq data 0 dash) data) :junk-allowed t))
         (b (if dash (parse-integer (subseq data (1+ dash)) :junk-allowed t) a)))
    (when (and a b)
      (let ((text (snapshot-text s)) (line 1) (from nil) (to nil))
        (loop for k below (length text)
              do (when (and (= line a) (null from)) (setf from k))
                 (when (char= (char text k) #\Newline)
                   (incf line)
                   (when (and (= line (1+ b)) (null to)) (setf to k))))
        (when (and (= line a) (null from)) (setf from (length text)))
        (values (or from 0) (or to (length text)))))))

(defun resolve-anchor (s pointer)
  "The element of S that POINTER identifies.

   Parts are tried LEFT TO RIGHT and the first that identifies something
   wins (XPointer Framework §3.3), so `func(C.bump())lines(12-18)' degrades
   to a line range when the declaration is gone. Returns (values INDEX PART)
   — which part answered, because for a two-layer anchor that is the
   interesting signal, not a detail.

   Refuses rather than guesses: :unparsable, :no-scheme, :ambiguous naming
   every candidate, or :unresolved naming the part that failed last."
  (let ((parts (anchor-parts pointer)))
    (unless parts
      (anchor-refuse :unparsable "~S does not parse as XPointer parts" pointer))
    (let ((known (remove-if-not (lambda (p) (member (car p) +anchor-schemes+ :test #'string=))
                                parts)))
      (unless known
        (anchor-refuse :no-scheme "no part of ~S names an anchor scheme; ~
                                   expected one of ~{~A~^, ~}"
                       pointer +anchor-schemes+))
      (dolist (part known)
        (let ((whole (format nil "~A(~A)" (car part) (cdr part))))
          (if (string= (car part) "lines")
              (multiple-value-bind (from to) (%lines-span s (cdr part))
                (when from
                  ;; the innermost element the range contains outright
                  (let ((best nil))
                    (loop for k below (snapshot-count s)
                          do (let ((ks (elt-start s k)) (ke (elt-end s k)))
                               (when (and ks ke (<= from ks) (<= ke to)
                                          (or (null best)
                                              (> (- ke ks)
                                                 (- (elt-end s best) (elt-start s best)))))
                                 (setf best k))))
                    (when best (return-from resolve-anchor (values best whole))))))
              (let ((hits (remove whole (anchor-index s :disambiguate (search " -> " whole))
                                  :key #'car :test (complement #'string=))))
                (cond
                  ((= 1 (length hits))
                   (return-from resolve-anchor (values (cdr (first hits)) whole)))
                  ((> (length hits) 1)
                   (anchor-refuse :ambiguous
                                  "~A names ~D declarations (elements ~{~D~^, ~}); ~
                                   it is not an address"
                                  whole (length hits) (mapcar #'cdr hits))))))))
      (anchor-refuse :unresolved
                     "no part of ~S resolves here; last tried ~A(~A)"
                     pointer (car (first (last known))) (cdr (first (last known)))))))

(defun anchor-stale-p (s pointer)
  "How POINTER stands against S: :RESOLVED with the part that answered,
   or :GONE.

   WHICH PART ANSWERED IS THE SIGNAL, not a detail. A two-layer anchor that
   resolves by its second part when its first is gone says the declaration
   moved and the proposal may still be good; the reverse says the
   declaration stands and the marker went. A bare `stale' throws both away."
  (handler-case (multiple-value-bind (index part) (resolve-anchor s pointer)
                  (values :resolved part index))
    (anchor-refused (c) (values :gone (refusal-message c) nil))))

;;; ---------------------------------------------------------------------------
;;; The editor's door
;;;
;;; A proposal holds a NodeID and has to store something that outlives it, so
;;; these three — not the snapshot/index forms above — are what a consumer
;;; calls. The index forms stay internal: an element index is this revision's
;;; coordinate, which is the very thing an anchor exists to replace.

(defun node-anchor (e id)
  "The anchor to GIVE OUT for the node ID names in editor E: short where it
   is unique, disambiguated where it is not, refused where even that does
   not separate it. What `propose_edit' stores instead of the NodeID."
  (unless (editor-contains-p e id)
    (anchor-refuse :not-anchorable "~A is not in revision ~D" id (editor-revision e)))
  (anchor-for (editor-snapshot e) (%index e id)))

(defun anchor-node (e pointer)
  "The node POINTER identifies in E now, and the part that answered.
   Returns (values NODE-ID PART). The other direction: what a proposal
   stored earlier resolves to against the file as it stands."
  (multiple-value-bind (i part) (resolve-anchor (editor-snapshot e) pointer)
    (values (aref (editor-ids e) i) part)))

(defun editor-anchors (e)
  "Every anchorable node of E as (ANCHOR . NODE-ID), in document order.
   The review panel's index, and what makes \"which anchors does this file
   offer\" answerable without walking the tree twice."
  (let ((snap (editor-snapshot e)) (ids (editor-ids e)))
    (loop for cell in (anchor-index snap)
          collect (cons (car cell) (aref ids (cdr cell))))))
