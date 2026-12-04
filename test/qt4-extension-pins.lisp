;;;; test/qt4-extension-pins.lisp — the xqueryx-tests pins that load the QT4
;;;; gate's optional extension systems (xquery-update, expath-binary,
;;;; expath-file) as a gate suite of their own, label qt4-extension-pins
;;;; (internal record plan-0214, David's decision 321, 2026-11-13).
;;;;
;;;; WHY ITS OWN LABEL. TEST-XQUERY-READER-DQ6-CORPORA-40's QT4 owner cells
;;;; ran the QT4 corpus through CALL-WITH-QT4-CORPUS, which loads the three
;;;; systems, so every gate image held them from xqueryx-tests on,
;;;; :include-qt3 or not (internal record plan-0207 R2). DQ6 was the first of the pins that
;;;; load them; the others below would have loaded them next. They MOVED
;;;; here, checks unchanged in label, expected and actual, and
;;;; xqueryx-tests' count fell by the checks they are; xqueryx-tests' last
;;;; cell (TEST-PLAN-0214-QT4-EXTENSIONS-ABSENT) proves the image free of
;;;; the three after it.
;;;;
;;;; HOW IT RUNS. RUN-ALL runs it in a CHILD SBCL (RUN-SUITE-IN-CHILD) whose
;;;; system is cl-xml-vocabularies/test, which holds the pins
;;;; (test/xqueryx-tests.lisp) and the harness; the child loads the
;;;; extensions, the gate image does not, as internal record plan-0194 moved the
;;;; clos-navigator's pins. RUN gives the harness's (values PASS FAIL
;;;; [SKIP]). By hand, with the test system loaded:
;;;;   (load "test/qt4-extension-pins.lisp") (qt4-extension-pins:run)

(defpackage #:qt4-extension-pins
  (:use #:cl)
  (:export #:run #:+pins+))

(in-package #:qt4-extension-pins)

(defparameter +pins+
  '(;; DQ6's QT4 owner cells: the first to load the three
    cl-xml-vocabularies/test::test-xquery-reader-dq6-qt4-owner
    ;; XQUF U2, the facility on (ENSURE-QT4-OPTIONAL-EXTENSIONS)
    cl-xml-vocabularies/test::test-xquf-u2-on
    ;; E2, E3: EXPath Binary and File 1.0 (CALL-WITH-FUNCTION-LIBRARY)
    cl-xml-vocabularies/test::test-xquery-reader-expath-binary
    cl-xml-vocabularies/test::test-xquery-reader-expath-file
    ;; E4: the extensions in the gate (CALL-WITH-OPTIONAL-EXTENSIONS)
    cl-xml-vocabularies/test::test-xquery-reader-expath-gap
    ;; afl-pt P1: an extension's row (ENSURE-QT4-OPTIONAL-EXTENSIONS)
    cl-xml-vocabularies/test::test-xquery-reader-pt1-extension-channel
    ;; XQUF G1, G2 (XQUF-G-OUTCOME: ENSURE-QT4-OPTIONAL-EXTENSIONS)
    cl-xml-vocabularies/test::test-xquf-g1-types
    cl-xml-vocabularies/test::test-xquf-g2-no-inherit
    ;; internal record plan-0331: XQUF 3.0 §7.5's try/catch (XQUF-U2-OUTCOME)
    cl-xml-vocabularies/test::test-plan-0331-xquf-try-catch
    ;; internal record plan-0332: XQUF 3.0's remaining twelve (XQUF-U2-OUTCOME)
    cl-xml-vocabularies/test::test-plan-0332-xquf-rest
    ;; internal record plan-0340: XQUF 3.0's category rules on every operand (XQUF-U2-OUTCOME)
    cl-xml-vocabularies/test::test-plan-0340-xquf-walker
    ;; internal record plan-0348: four XQUF doors (XQUF-U2-OUTCOME), and the :try
    ;; registration over a reload of src/xquery/eval.lisp
    cl-xml-vocabularies/test::test-plan-0348-xquf-doors
    cl-xml-vocabularies/test::test-plan-0348-try-reload
    ;; internal record plan-0354: four XQUF doors (XQUF-U2-OUTCOME, XQUF-G-OUTCOME)
    cl-xml-vocabularies/test::test-plan-0354-xquf-doors
    ;; internal record plan-0362: a function item's updating flag; an imported library's
    ;; updating functions (XQUF-U2-OUTCOME)
    cl-xml-vocabularies/test::test-plan-0362-xquf-flag-and-libraries
    ;; internal record plan-0455: XQUF 3.0 §2.3.2's updating function assertions
    ;; (XQUF-U2-OUTCOME)
    cl-xml-vocabularies/test::test-plan-0455-updating-function-assertions
    ;; internal record plan-0462: a function test's assertion arguments, kept and printed
    ;; (it turns the facility on as internal record plan-0455's does)
    cl-xml-vocabularies/test::test-plan-0462-function-test-assertion-arguments
    ;; internal record plan-0373 B: replaceNode then delete of one node (XQUF-U2-OUTCOME)
    cl-xml-vocabularies/test::test-plan-0373-xquf-replace-then-delete
    ;; internal record plan-0367: the update check's set by expanded name; fn:put by
    ;; its expanded name (XQUF-U2-OUTCOME)
    cl-xml-vocabularies/test::test-plan-0367-updating-set-by-name
    ;; internal record plan-0432: fn:put#3's serialization parameters (XQUF-U2-OUTCOME)
    cl-xml-vocabularies/test::test-plan-0432-put-params
    ;; internal record plan-0440: upd:applyUpdates is atomic (XQUF-U2-OUTCOME's arrangement)
    cl-xml-vocabularies/test::test-plan-0440-apply-atomic
    ;; internal record plan-0443: the update export and pul-wire's receiver held to it
    ;; (internal record plan-0433 R8; it loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0443-pul-export
    ;; internal record plan-0480: XQUF revalidation strict and lax (it loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0480-revalidation
    ;; internal record plan-0456: xml:id's is-id, a renamed copy's bindings, the export's
    ;; grant and fault (it loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0456-xml-id-and-rename-bindings
    ;; internal record plan-0489: the update grammar delta and category table as data
    ;; (EMIT-XQUF loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0489-xquf-grammar-and-categories
    ;; internal record plan-0470: the XQUF receiver's quota-update-list (it loads
    ;; xquery-update)
    cl-xml-vocabularies/test::test-plan-0470-update-list-quota
    ;; internal record plan-0496: the update forms in XQueryX, written, read and exported
    cl-xml-vocabularies/test::test-plan-0496-xquf-xqueryx
    ;; internal record plan-0501: revalidationDecl, and the forms with no standard spelling
    cl-xml-vocabularies/test::test-plan-0501-xqueryx-gaps
    ;; internal record plan-0508: the update export's receiver revalidates (it loads
    ;; xquery-update)
    cl-xml-vocabularies/test::test-plan-0508-receiver-revalidation
    ;; internal record plan-0522: a port's owed trees revalidated by CL (it loads
    ;; xquery-update)
    cl-xml-vocabularies/test::test-plan-0522-owed-revalidation
    ;; internal record plan-0521: each list's mode, stated per list and checked (it loads
    ;; xquery-update)
    cl-xml-vocabularies/test::test-plan-0521-per-list-revalidation-mode
    ;; internal record plan-0532: a library module's own revalidation mode, the default
    ;; skip included (it loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0532-library-own-revalidation
    ;; internal record plan-0548: a main module's own revalidation mode, the default skip,
    ;; and a library's settings on the wire (it loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0548-main-module-default-and-library-settings
    ;; internal record plan-0549: pul-wire's ERROR-CODE outside the test image (it loads
    ;; xquery-update)
    cl-xml-vocabularies/test::test-plan-0549-error-code-outside-test-image
    ;; internal record plan-0564: an inline function item's own revalidation mode (it
    ;; loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0564-inline-function-static-context
    ;; internal record plan-0563: ERROR-CODE's reader called bare, its scrape marked (it
    ;; loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0563-error-code-no-silent-scrape
    ;; internal record plan-0582: the update export's row ends the run on a reader failure
    ;; (it loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0582-xquf-row-ends-the-run
    ;; internal record plan-0604: a copy modify order by key applies one list per tuple
    ;; (it loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0604-copy-modify-key-lists
    ;; internal record plan-0665: the update export the same bytes on any day (it loads
    ;; xquery-update)
    cl-xml-vocabularies/test::test-plan-0665-update-export-day
    ;; internal record plan-0659: a renamed element's default namespace reaches no child
    ;; (it loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0659-rename-default-namespace
    ;; internal record plan-0733: each primitive's edit is the shared change layer's (it
    ;; loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0733-xquf-on-the-layer
    ;; internal record plan-0735: a text node emptied among other edits of one list (it
    ;; loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0735-emptied-text-node
    ;; internal record plan-0741: a list made of a change log's document told by it (it
    ;; loads xquery-update and the web layer)
    cl-xml-vocabularies/test::test-plan-0741-told-update-lists
    ;; internal record plan-0746: the attributes a schema gives a tree typed in place,
    ;; written (it loads xquery-update)
    cl-xml-vocabularies/test::test-plan-0746-defaults-written
    ;; internal record plan-0746: a revalidation inserts its defaults, told to a change log
    ;; (it loads xquery-update and the web layer)
    cl-xml-vocabularies/test::test-plan-0746-revalidation-told
    ;; internal record plan-0753: a validated attribute's string value, at every door, and
    ;; told (it loads xquery-update and the web layer)
    cl-xml-vocabularies/test::test-plan-0753-normalized-attributes
    ;; internal record plan-0753: an element's default or fixed value, inserted at every
    ;; door, and told (it loads xquery-update and the web layer)
    cl-xml-vocabularies/test::test-plan-0753-element-defaults
    ;; X1, X2: EXPath Binary and File 4.0 (CALL-WITH-FUNCTION-LIBRARY)
    cl-xml-vocabularies/test::test-xquery-reader-expath-binary-40
    cl-xml-vocabularies/test::test-xquery-reader-expath-file-40
    ;; afl-lead E1, E2 (CALL-WITH-FUNCTION-LIBRARY)
    cl-xml-vocabularies/test::test-xquery-reader-e1-choice-enum-door
    cl-xml-vocabularies/test::test-xquery-reader-e2-unsigned-byte-relabel
    ;; internal record plan-0054 S6: EXPORT-QT4-ORACLE and EXPORT-QT4-UNIVERSE run in
    ;; CALL-WITH-QT4-CORPUS (found by internal record plan-0214 S2's load trace, the
    ;; others moved)
    cl-xml-vocabularies/test::test-xquery-reader-plan-0054-s6-port-questions
    ;; internal record plan-0067 S3: EXPORT-QT4-ORACLE among the writers it checks
    cl-xml-vocabularies/test::test-xquery-reader-plan-0067-s3-header-layout
    ;; internal record plan-0097 S3 (loads expath-binary)
    cl-xml-vocabularies/test::test-plan-0097-expath-registered-home
    ;; internal record plan-0037 S6: EXPORT-QT4-ORACLE, the 4.0 oracle file
    cl-xml-vocabularies/test::test-xquery-reader-plan-0037-s6-qt4-oracle-file
    ;; internal record plan-0047 S7 (CALL-WITH-OPTIONAL-EXTENSIONS)
    cl-xml-vocabularies/test::test-xquery-reader-gd5-07-optional-extension-feature
    ;; internal record plan-0147's trust boundaries (S4: ENSURE-QT4-OPTIONAL-EXTENSIONS) and
    ;; internal record plan-0161's follow-ups (its fixture: expath-file)
    cl-xml-vocabularies/test::test-plan-0147-trust-boundaries
    cl-xml-vocabularies/test::test-plan-0161-trust-follow-ups
    ;; internal record plan-0523: TEMP-NAME's random state per thread (loads expath-file)
    cl-xml-vocabularies/test::test-plan-0523-temp-name-per-thread
    ;; internal record plan-0528: temporary names created exclusively (loads expath-file)
    cl-xml-vocabularies/test::test-plan-0528-temp-exclusive)
  "The pins, in the order RUN-XQUERYX-TESTS called them before internal record plan-0214:
   every one whose code loads xquery-update, expath-binary or expath-file
   (internal record plan-0214 S1: the load trace, and lisp-search for the loaders; S2: a
   trace of the loads left in the gate image once these had moved, which
   found internal record plan-0054 S6).")

(defun run ()
  "The harness's (values PASS FAIL [SKIP]) of +PINS+, each called in turn
   with the harness's counts reset first (CL-XML-VOCABULARIES/TEST's
   RESET-COUNTS and REPORT, as RUN-XQUERYX-TESTS counts them). The pins'
   fixtures are the harness's own: it grants the parse trust
   (DOM:*TRUST-EXTERNAL* NIL by default since decision 716, internal record plan-0442), as
   RUN-XQUERYX-TESTS does."
  (cl-xml-vocabularies/test::reset-counts)
  (format t "~%  qt4-extension-pins: ~d pins out of xqueryx-tests (internal record plan-0214)~%" (length +pins+))
  (let ((cl-xml-vocabularies/dom:*trust-external* t))
    (dolist (pin +pins+)
      ;; a pin that reads a spec copy this tree lacks is a skip naming it
      ;; (WITH-SPEC-COPIES, internal record plan-0683)
      (cl-xml-vocabularies/test::with-spec-copies ((string-downcase (symbol-name pin)))
        (funcall pin))))
  (cl-xml-vocabularies/test::report))
