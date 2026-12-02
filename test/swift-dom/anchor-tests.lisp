;;;; anchor-tests.lisp — src/swift-dom/anchor.lisp, every claim falsified.
;;;;
;;;; RUNS IN THE DEFAULT GATE, with no Swift toolchain, because the fixture's
;;;; canonical XML is COMMITTED beside its source and SNAPSHOT-FROM-XML reads
;;;; it directly. The anchoring logic is pure CL over that XML; only the
;;;; PARSE needs swift-syntax-xml, and that is the opt-in swift-dom-oracle
;;;; suite's subject. Splitting them this way is what keeps the part that can
;;;; be checked on every change actually checked on every change.
;;;;
;;;; The fixture is deliberately hostile: a return-type overload pair that
;;;; argument labels cannot separate, a shadowed local that is not an
;;;; identity at all, a nested type, THREE extensions of one type (one plain,
;;;; one adding a conformance, one extending the nested type), an init, a
;;;; subscript, an operator, and a protocol. Every scheme in the table was
;;;; falsified against `swiftc -typecheck' before being admitted — narrative
;;;; review-layer-anchoring-2026-10 records the eleven probes.

(defpackage #:swift-dom-anchor-tests
  (:use #:cl)
  (:local-nicknames (#:sd #:cl-xml-vocabularies/swift-dom))
  (:export #:run))

(in-package #:swift-dom-anchor-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun note (ok fmt &rest args)
  (if ok (incf *pass*) (incf *fail*))
  (unless ok
    (format t "~&  FAIL ~A~%" (apply #'format nil fmt args))))

(defun fixture ()
  "The snapshot, built from the COMMITTED XML — no toolchain, no subprocess."
  (let* ((dir (merge-pathnames "test/swift-dom/"
                               (asdf:system-source-directory :cl-xml-vocabularies)))
         (text (uiop:read-file-string (merge-pathnames "Fixture.swift" dir)
                                      :external-format :utf-8))
         (xml (uiop:read-file-string (merge-pathnames "Fixture.xml" dir)
                                     :external-format :utf-8)))
    (cl-xml-vocabularies/swift-dom::snapshot-from-xml text xml)))

(defun marked-fixture ()
  "The @ReviewAnchor fixture. A SECOND file rather than markers added to the
   first, so the derived table's expected list stays exactly what it was and
   a marker regression cannot be mistaken for a derived one.

   Marked.swift deliberately does NOT compile — `dup' is an id twice — and
   that is readable here because swift-syntax-xml only PARSES."
  (let* ((dir (merge-pathnames "test/swift-dom/"
                               (asdf:system-source-directory :cl-xml-vocabularies)))
         (text (uiop:read-file-string (merge-pathnames "Marked.swift" dir)
                                      :external-format :utf-8))
         (xml (uiop:read-file-string (merge-pathnames "Marked.xml" dir)
                                     :external-format :utf-8)))
    (cl-xml-vocabularies/swift-dom::snapshot-from-xml text xml)))

(defparameter +expected+
  '("type(Shaped)" "func(Shaped.area())"
    "type(Counter)" "property(Counter.count)" "property(Counter.name)"
    "func(Counter.init(name:))" "func(Counter.bump())" "func(Counter.bump(by:))"
    "func(Counter.describe())" "func(Counter.describe())"
    "type(Counter.Inner)" "property(Counter.Inner.depth)" "func(Counter.Inner.bump())"
    "type(Counter.Mode)" "case(Counter.Mode.fast)" "case(Counter.Mode.slow)"
    "func(Counter.subscript(i:))"
    "func(Counter.reset())" "conformance(Counter: Shaped)" "func(Counter.area())"
    "func(Counter.Inner.reset())"
    "func(describe())" "property(topLevel)" "operator(<~>)" "func(outer())"
    "local(outer helper)" "local(outer helper)")
  "Every anchor the fixture mints, exactly. Written out rather than counted,
   because a count passes while the spelling is wrong — which is how the
   owner path was reversed (`property(Inner.Counter.depth)') and read
   correctly for every one-level owner.")

(defun check-minting (s)
  (let ((got (mapcar #'car (sd:anchor-index s))))
    (note (= (length got) (length +expected+))
          "minted ~D anchors, expected ~D" (length got) (length +expected+))
    (note (equal (sort (copy-list got) #'string<)
                 (sort (copy-list +expected+) #'string<))
          "minted set differs: only-got ~A / only-expected ~A"
          (set-difference got +expected+ :test #'string=)
          (set-difference +expected+ got :test #'string=))
    ;; the two normalisation claims, named rather than left to the set
    (note (member "func(Counter.reset())" got :test #'string=)
          "a member of `extension Counter' must anchor on the TYPE")
    (note (member "func(Counter.Inner.reset())" got :test #'string=)
          "a member of `extension Counter.Inner' must anchor on the nested TYPE")
    (note (not (member "property(Inner.Counter.depth)" got :test #'string=))
          "the owner path must read outermost-first")
    (note (member "conformance(Counter: Shaped)" got :test #'string=)
          "a conformance is unique and must be minted")
    (note (= 1 (count-if (lambda (a) (search "conformance(" a)) got))
          "a plain extension adds no conformance and so has no identity")))

(defun check-round-trip (s)
  "Every unambiguous anchor must resolve to the element it was minted for.
   The round trip is true by CONSTRUCTION — resolution is defined as minting
   — so this asserts the construction, and would catch any later shortcut
   that resolved by reading the pointer back instead."
  (let ((ok 0) (ambiguous '()) (wrong 0))
    (loop for (a . i) in (sd:anchor-index s)
          do (handler-case
                 (let ((j (sd:resolve-anchor s a)))
                   (if (= i j) (incf ok) (incf wrong)))
               (sd:anchor-refused (c)
                 (if (eq (sd:refusal-reason c) :ambiguous)
                     (pushnew a ambiguous :test #'string=)
                     (incf wrong)))))
    (note (zerop wrong) "~D anchors resolved to the wrong element" wrong)
    (note (= 23 ok) "~D anchors resolved, expected 23" ok)
    (note (equal (sort ambiguous #'string<)
                 '("func(Counter.describe())" "local(outer helper)"))
          "the ambiguous set must be exactly the return-type overload and the ~
           shadowed local; got ~A" ambiguous)))

(defun check-disambiguation (s)
  "The overload labels cannot separate must separate by return type, and
   ANCHOR-FOR must do it without being asked."
  (let ((longs '()))
    (loop for i below (sd::snapshot-count s)
          when (and (string= (sd::elt-tag s i) "func")
                    (equal (sd::elt-attr s i "name") "describe")
                    (sd:anchor-of s i)
                    (string= (sd:anchor-of s i) "func(Counter.describe())"))
            ;; A refusal here must FAIL a check, not escape: an unhandled
            ;; condition aborts RUN, and the gate then sees an error with no
            ;; counts instead of a red cell. Found by a mutant that made
            ;; ANCHOR-FOR refuse and crashed the suite rather than failing it.
            ;; A STRING, not a list: the comparison below sorts with
            ;; STRING<, which cannot compare a list, so a list here would
            ;; trade one crash for another.
            do (push (handler-case (sd:anchor-for s i)
                       (sd:anchor-refused (c)
                         (format nil "REFUSED:~(~A~)" (sd:refusal-reason c))))
                     longs))
    (note (equal (sort longs #'string<)
                 '("func(Counter.describe() -> Int)"
                   "func(Counter.describe() -> String)"))
          "anchor-for must disambiguate the overload pair; got ~A" longs)
    ;; and the disambiguated forms must resolve
    (dolist (a longs)
      (note (handler-case (integerp (sd:resolve-anchor s a))
              (sd:anchor-refused () nil))
            "the disambiguated ~A must resolve" a))))

(defun check-refusals (s)
  "Each reason fires, the message names the subject, and the set of reasons
   the code can produce is exactly +ANCHOR-REASONS+ — TOTALITY, as the
   coercion kernel asserts for *CONVERSION-REASONS*."
  (let ((seen '()))
    (flet ((refuses (pointer reason)
             (handler-case (progn (sd:resolve-anchor s pointer)
                                  (note nil "~S should have refused" pointer))
               (sd:anchor-refused (c)
                 (pushnew (sd:refusal-reason c) seen)
                 (note (eq (sd:refusal-reason c) reason)
                       "~S refused ~A, expected ~A"
                       pointer (sd:refusal-reason c) reason)
                 (note (plusp (length (sd:refusal-message c)))
                       "~S refused with an empty message" pointer)))))
      (refuses "func(Counter.bump()" :unparsable)
      (refuses "zzz(1)" :no-scheme)
      (refuses "func(Counter.nope())" :unresolved)
      (refuses "func(Counter.describe())" :ambiguous))
    ;; :not-anchorable comes from minting, not resolving
    (handler-case
        (let ((i (loop for k below (sd::snapshot-count s)
                       when (string= (sd::elt-tag s k) "token") return k)))
          (sd:anchor-for s i)
          (note nil "a token should not be anchorable"))
      (sd:anchor-refused (c)
        (pushnew (sd:refusal-reason c) seen)
        (note (eq (sd:refusal-reason c) :not-anchorable)
              "a token refused ~A" (sd:refusal-reason c))))
    (note (null (set-difference seen sd:+anchor-reasons+))
          "reasons produced outside the declared set: ~A"
          (set-difference seen sd:+anchor-reasons+))
    (note (null (set-difference sd:+anchor-reasons+ seen))
          "declared reasons never produced here: ~A"
          (set-difference sd:+anchor-reasons+ seen))))

(defun check-fallback (s)
  "XPointer Framework §3.3: parts left to right, the first that identifies
   wins, and WHICH ONE answered is reported — for a two-layer anchor that is
   the signal, not a detail."
  (multiple-value-bind (i part)
      (sd:resolve-anchor s "func(Counter.gone())lines(20-21)")
    (note (integerp i) "a dead first part must fall through to lines()")
    (note (and part (search "lines(" part))
          "resolve must report WHICH part answered; got ~A" part))
  (multiple-value-bind (i part) (sd:resolve-anchor s "property(Counter.count)")
    (declare (ignore i))
    (note (string= part "property(Counter.count)")
          "a first part that resolves must be the one reported; got ~A" part))
  (multiple-value-bind (state part) (sd:anchor-stale-p s "func(Counter.bump())")
    (declare (ignore part))
    (note (eq state :resolved) "a live anchor must read :resolved, got ~A" state))
  (multiple-value-bind (state part) (sd:anchor-stale-p s "func(Counter.gone())")
    (declare (ignore part))
    (note (eq state :gone) "a dead anchor must read :gone, got ~A" state)))

(defun check-parts ()
  "The parts splitter, which must agree with rev-uri's %PARTS: balanced
   parens inside data need no escape — which is what lets a signature be
   written as it reads — and ^( ^) ^^ escape the rest."
  (note (equal (sd:anchor-parts "func(f(a:))") '(("func" . "f(a:)")))
        "balanced parens inside data need no escaping")
  (note (equal (sd:anchor-parts "func(f())lines(1-2)")
               '(("func" . "f()") ("lines" . "1-2")))
        "two parts must split left to right")
  (note (equal (sd:anchor-parts "operator(^(^))") '(("operator" . "()")))
        "^( and ^) must escape to literal parens")
  (note (null (sd:anchor-parts "func(f()")) "an unbalanced pointer must not parse")
  (note (null (sd:anchor-parts "bare")) "a bare name is not parts")
  (note (sd:anchor-pointer-p "func(f())") "a known scheme is an anchor")
  (note (not (sd:anchor-pointer-p "zzz(1)")) "an unknown scheme is not an anchor"))

(defun check-marker (s)
  "The @ReviewAnchor layer: minted, layered over the derived table, and
   degrading BOTH WAYS under §3.3.

   The two directions are the point of writing both parts, so both are
   asserted here rather than only the happy one: a RENAMED declaration
   still resolves by its marker, which no derived anchor can do; and a
   DELETED marker still resolves by the derived part, which the marker
   alone could not. And in each case resolution reports WHICH part
   answered, because that is what tells a reviewer which thing happened."
  (flet ((anchor-at (name)
           (loop for i below (sd::snapshot-count s)
                 when (equal (sd::elt-attr s i "name") name)
                   do (handler-case (return (sd:anchor-for s i))
                        (sd:anchor-refused (c) (return (list :refused (sd:refusal-reason c))))))))
    ;; layered, marker first
    (note (equal (anchor-at "bump") "anchor(bump-fix)func(Counter.bump())")
          "a marked func must layer marker-then-derived; got ~S" (anchor-at "bump"))
    (note (equal (anchor-at "count") "anchor(count-slot)property(Counter.count)")
          "a marked property must layer too; got ~S" (anchor-at "count"))
    ;; the marker rides WITH the disambiguator, not instead of it
    (note (equal (anchor-at "describe") "anchor(describe-int)func(Counter.describe() -> Int)")
          "a marked overload keeps its disambiguated derived tail; got ~S"
          (anchor-at "describe"))
    ;; @available beside the marker: matched BY NAME, not by position
    (note (equal (anchor-at "reset") "anchor(legacy-reset)func(Counter.reset())")
          "another attribute beside the marker must not hide it; got ~S"
          (anchor-at "reset"))
    ;; and a non-marker attribute that DOES carry a string, standing first:
    ;; matching by position mints "use bump" from it. @available could not
    ;; catch this, because its arguments hold no string and the wrong match
    ;; merely returned nothing.
    (note (equal (anchor-at "bumpTwice")
                 "anchor(deprecated-coexist)func(Counter.bumpTwice())")
          "the marker must be matched by NAME past a string-bearing attribute; got ~S"
          (anchor-at "bumpTwice"))
    ;; an unmarked declaration still gets the derived anchor alone
    (note (equal (anchor-at "plain") "func(Counter.plain())")
          "an unmarked declaration keeps the derived anchor; got ~S" (anchor-at "plain"))
    ;; a duplicate id does not compile, and minting says so
    (note (equal (anchor-at "first") '(:refused :ambiguous))
          "a duplicated id must refuse; got ~S" (anchor-at "first")))
  ;; §3.3, both directions, and which part answered
  (flet ((via (pointer)
           (handler-case (multiple-value-bind (i part) (sd:resolve-anchor s pointer)
                           (declare (ignore i))
                           part)
             (sd:anchor-refused (c) (list :refused (sd:refusal-reason c))))))
    (note (equal (via "anchor(bump-fix)func(Counter.bump())") "anchor(bump-fix)")
          "with both layers live the MARKER answers; got ~S"
          (via "anchor(bump-fix)func(Counter.bump())"))
    (note (equal (via "anchor(bump-fix)func(Counter.renamed())") "anchor(bump-fix)")
          "a RENAMED declaration must still resolve by its marker; got ~S"
          (via "anchor(bump-fix)func(Counter.renamed())"))
    (note (equal (via "anchor(gone)func(Counter.bump())") "func(Counter.bump())")
          "a DELETED marker must fall through to the derived part; got ~S"
          (via "anchor(gone)func(Counter.bump())"))
    (note (equal (via "anchor(dup)") '(:refused :ambiguous))
          "a duplicated id must refuse on resolve too; got ~S" (via "anchor(dup)")))
  ;; the stale report carries the layer
  (multiple-value-bind (state part) (sd:anchor-stale-p s "anchor(bump-fix)func(Counter.renamed())")
    (note (and (eq state :resolved) (equal part "anchor(bump-fix)"))
          "stale-p must report :resolved AND the answering part; got ~A / ~S" state part))
  (multiple-value-bind (state part) (sd:anchor-stale-p s "anchor(gone)func(Counter.alsoGone())")
    (declare (ignore part))
    (note (eq state :gone) "both layers dead must read :gone; got ~A" state))
  (note (member "anchor" sd:+anchor-schemes+ :test #'string=)
        "`anchor' must be in the dispatch set")
  (note (string= (first sd:+anchor-schemes+) "anchor")
        "`anchor' must come first — that is the order §3.3 tries"))

(defun run ()
  (let ((*pass* 0) (*fail* 0))
    (let ((s (fixture)))
      (check-minting s)
      (check-round-trip s)
      (check-disambiguation s)
      (check-refusals s)
      (check-fallback s)
      (check-parts)
      (check-marker (marked-fixture)))
    (values *pass* *fail*)))
