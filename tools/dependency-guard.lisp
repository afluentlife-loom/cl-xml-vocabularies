;;;; tools/dependency-guard.lisp — the load graph as a checked property.
;;;;
;;;; "Interop should be loadable but not automatically included" (David,
;;;; 2026-08-18). That is a statement about the LOAD GRAPH, not about
;;;; call sites: removing every `stp:` call from a file changes nothing
;;;; if the system that file belongs to still names cxml-stp, or
;;;; depends on one that does. Increments 1–4 of the STP removal moved
;;;; internals and left the graph untouched; the 2026-08-19 split of
;;;; cl-xml-vocabularies/dom into a core plus dom-stp / dom-fxml /
;;;; dom-cxml is what changed it. This guard says whether it STAYS
;;;; changed.
;;;;
;;;; It asks ASDF, not the image: which systems does X transitively
;;;; depend on? An image can have a package loaded for a dozen reasons;
;;;; the dependency closure is the fact that survives a fresh boot.
;;;;
;;;; Usage (cold image):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/dependency-guard.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/dependency-guard:run)'

(defpackage #:cl-xml-vocabularies/dependency-guard
  (:nicknames #:dependency-guard)
  (:use #:cl)
  (:export #:run #:closure))

(in-package #:cl-xml-vocabularies/dependency-guard)

(defun name-of (dep)
  "The lowercase system name of DEP, one :depends-on entry: a versioned, a
   feature-conditional or a (:require NAME) entry is its NAME — most
   in-project edges are written (:require ...) (the trunk rule,
   cl-xml-vocabularies.asd) and are edges all the same."
  (cond ((stringp dep) (string-downcase dep))
        ((symbolp dep) (string-downcase (symbol-name dep)))
        ((and (consp dep) (member (first dep) '(:version :require)))
         (name-of (second dep)))
        ((and (consp dep) (eq (first dep) :feature))
         (name-of (third dep)))
        (t nil)))

(defun direct-names (depends-on)
  "The names DEPENDS-ON, a system's own :depends-on list, names, in order."
  (remove nil (mapcar #'name-of depends-on)))

(defun closure (system-name)
  "Every system SYSTEM-NAME transitively depends on, as lowercase names.
   Feature-conditional and versioned dependency specs are reduced to
   their system name."
  (let ((seen (make-hash-table :test #'equal)) (out '()))
    (labels ((walk (n)
               (unless (gethash n seen)
                 (setf (gethash n seen) t)
                 (let ((sys (ignore-errors (asdf:find-system n nil))))
                   (when sys
                     (dolist (d (asdf:system-depends-on sys))
                       (let ((dn (name-of d)))
                         (when dn (push dn out) (walk dn)))))))))
      (walk (string-downcase (string system-name))))
    (remove-duplicates out :test #'string=)))

(defparameter *assertions*
  '(;; The core carries NO XML library of its own. cl-xml-xmlns (via
    ;; the base vocabulary system) does bring fxml/cxml today — that is
    ;; outside this arc and outside src/dom, and is not asserted here.
    ("cl-xml-vocabularies/dom"      :must-not ("cxml-stp"))
    ;; Each backend brings ITS library and never another's, so fxml and
    ;; cxml do not meet through us.
    ("cl-xml-vocabularies/dom-stp"  :must ("cxml-stp") :must-not ())
    ("cl-xml-vocabularies/dom-fxml" :must ("fxml")     :must-not ("cxml-stp"))
    ("cl-xml-vocabularies/dom-cxml" :must-not ("cxml-stp"))
    ;; The HTML backend (2026-09-02) brings cl-html5-parser; like its
    ;; siblings it stays off cxml-stp. (fxml and cxml still arrive
    ;; through the base vocabulary system, as the dom row's comment
    ;; says — not asserted here for the same reason it is not there.)
    ("cl-xml-vocabularies/dom-html5" :must ("cl-html5-parser") :must-not ("cxml-stp"))
    ;; fn:parse-html's system (the H queue, 2026-10-14) brings the HTML parser
    ;; through dom-html5 and no other; since the H2 queue (David: `bring it in
    ;; by default') the XPath facade brings it, and so everything above it
    ("cl-xml-vocabularies/html" :must ("cl-html5-parser") :must-not ("cxml-stp"))
    ("cl-xml-vocabularies/xpath" :must ("cl-html5-parser"))
    ("cl-xml-vocabularies/impl" :must ("cl-html5-parser"))
    ;; The subsystems moved off STP in this arc stay off it: their
    ;; declared closure must not reach cxml-stp. This is the line that
    ;; turns "we removed the calls" into "and it cannot come back
    ;; unnoticed".
    ("cl-xml-vocabularies/rdf"      :must-not ("cxml-stp"))
    ;; ▶ These two were OFF on this guard's first run (2026-08-19,
    ;; morning) and the guard was right to refuse them: both systems
    ;; were STP-free themselves but sat on /xpath -> /xpath-fn, which
    ;; still parsed fn:doc / fn:parse-xml / fn:json-to-xml into STP and
    ;; read fn:base-uri off an STP slot. That residual moved the same
    ;; day — the parses onto the scaffold reader, base-uri into the
    ;; navigator protocol — and these came back on. Together with
    ;; xpath-fn below they say the whole XQuery / SPARQL / XPath stack
    ;; is STP-free BY CONSTRUCTION, not by inspection.
    ("cl-xml-vocabularies/xpath-fn" :must-not ("cxml-stp"))
    ("cl-xml-vocabularies/xpath"    :must-not ("cxml-stp"))
    ("cl-xml-vocabularies/sparql"   :must-not ("cxml-stp"))
    ;; ▶ ON, 2026-08-19 evening. These were off all day for three
    ;; reasons that fell one at a time: the STP result sink (moved to
    ;; xslt-stp, am); the `:finish :document` contract whose readers were
    ;; the drivers (moved to the navigator, default flipped to :raw, pm);
    ;; and the serialiser — the fxml sax-proxy chain that consumed an
    ;; stp:document, kept alive by ONE feature (character maps) that had
    ;; never moved to PIECE-TO-XML-OCTETS. docs/serialiser-scope.md
    ;; measured zero traffic to the chain on every corpus; the feature
    ;; moved; the chain went to xslt-stp with the sink it serves. The
    ;; whole XSLT and XQuery stack is STP-free BY CONSTRUCTION, and this
    ;; line is what says so.
    ("cl-xml-vocabularies/xslt"     :must-not ("cxml-stp"))
    ;; ▶ xquery came ON with xslt this evening and went straight back
    ;; OFF, and this time the guard found something REAL rather than a
    ;; residual: /xquery's element / attribute / text / comment / PI
    ;; constructors build STP nodes and always have. The dependency was
    ;; hidden because /xslt carried cxml-stp and /xquery rode on it;
    ;; the moment /xslt stopped, the gate failed to load eval.lisp. It
    ;; is now DECLARED on /xquery, which is the truth. Closing it is the
    ;; constructed-node representation (docs/constructed-nodes-spec.md)
    ;; — a piece port was tried and reverted on 2026-08-18 for a reason
    ;; that is a property of pieces, not a bug.
    ;; ▶ ON 2026-10-02, all three. 0fc72010 built the constructors
    ;; through the sink protocol with detached roots (BUILD-DETACHED),
    ;; which is what the reverted piece port lacked; /xquery's line and
    ;; its STP nickname went the same day. The umbrella and the web
    ;; layer reached cxml-stp only through /xquery by then (impl's own
    ;; line dropped, web ported off STP) — narrative/stp-out-of-core-2026-10.
    ("cl-xml-vocabularies/xquery"   :must-not ("cxml-stp"))
    ("cl-xml-vocabularies/impl"     :must-not ("cxml-stp"))
    ("cl-xml-vocabularies-contrib/web" :must-not ("cxml-stp")) ; named so since internal record of 2026-12-03
    ;; ▶ fxml is NOT asserted for /xslt, and the guard's first run with
    ;; it on said why: /xslt names no fxml in code (the serialiser went
    ;; to xslt-stp), but the BASE vocabulary system cl-xml-vocabularies
    ;; reaches fxml through cl-xml-xmlns, and everything sits on the
    ;; base. That is beneath src/dom, beneath this arc, and a separate
    ;; job (the vocabulary system's own reader). Asserting it here would
    ;; be claiming more than was done. When the base is off fxml:
    ;;   ("cl-xml-vocabularies/xslt"     :must-not ("fxml"))
    ;; ▶ ON 2026-08-30, and NEITHER was asserted before that date —
    ;; not deliberately, the way /xquery's absence is deliberate;
    ;; nobody put them here. That gap is the whole story of this pair.
    ;; /xinclude was STP-only source (26 `stp:` sites in resolver.lisp,
    ;; 16 in htmx-rewrite.lisp) whose .asd had ALREADY been rewritten to
    ;; fxml by 6e95a4e; the system therefore stopped compiling the day
    ;; cxml-stp left the default graph (3d4a336, 2026-08-18) and stayed
    ;; broken for twelve days, because no assertion here and no suite
    ;; anywhere ever asked it to load. /xpointer was STP-free the whole
    ;; time — but nothing said so, which is the same exposure with a
    ;; luckier outcome.
    ;;
    ;; The `:must ("fxml")` on /xinclude is the positive half and it is
    ;; the more useful one: a MUST-NOT alone is satisfied by a system
    ;; that has no XML library at all, including one that has quietly
    ;; stopped being able to read a document. It says the port landed
    ;; on a named representation, not merely off the old one.
    ;;
    ;; ▶ ON 2026-11-25 (internal record of 2026-11-25) the representation it names is the
    ;; ENGINE'S OWN: internal record of 2026-11-25 (decision of 2026-11-25) took fxml and /dom-fxml out
    ;; of /xinclude's :depends-on, and `:must ("fxml")' stayed green
    ;; anyway — VACUOUSLY, since fxml (and /dom-fxml) still reach
    ;; /xinclude through /xpath-fn, which it must name for fn:'s shared
    ;; resolver. A closure cannot say what the port landed on; its own
    ;; :depends-on can, so the negative half is :direct-must-not.
    ("cl-xml-vocabularies/xpointer" :must-not ("cxml-stp"))
    ("cl-xml-vocabularies/xinclude" :must ("cl-xml-vocabularies/dom") :must-not ("cxml-stp")
                                    :direct-must-not ("fxml" "cl-xml-vocabularies/dom-fxml"))
    ;; The optional STP sink+serialiser, xslt-stp, was asserted here to
    ;; bring both (:must ("cxml-stp" "fxml")) until internal record of 2026-12-06 retired it
    ;; (decision of 2026-12-06): no system holds an STP result sink now.
    ;; The backends stay OPTIONAL: nothing in the core's own closure
    ;; names them.
    ("cl-xml-vocabularies/dom"      :must-not ("cl-xml-vocabularies/dom-stp"
                                               "cl-xml-vocabularies/dom-fxml"
                                               "cl-xml-vocabularies/dom-cxml"
                                               "cl-xml-vocabularies/dom-html5"
                                               "cl-html5-parser")))
  "(system &key must must-not direct-must-not) — MUST names must appear in
   the transitive closure; MUST-NOT names must not; DIRECT-MUST-NOT names
   must not appear in the system's own :depends-on.")

(defun run ()
  "Returns (values pass fail)."
  (let ((pass 0) (fail 0))
    ;; planted: an edge written (:require ...) is seen by :direct-must-not
    (if (equal (direct-names '("a" (:require #:b) (:version "c" "1") (:feature :sbcl (:require "d"))))
               '("a" "b" "c" "d"))
        (incf pass)
        (progn (incf fail)
               (format t "~&  FAIL planted: a (:require ...) dependency is not read as the system it names~%")))
    (dolist (a *assertions*)
      (destructuring-bind (sys &key must must-not direct-must-not) a
        (let ((c (closure sys))
              (direct (direct-names (asdf:system-depends-on (asdf:find-system sys)))))
          ;; DIRECT-MUST-NOT: SYS's own :depends-on, not its closure — what
          ;; a system lands on when a dependency it must name brings the
          ;; library anyway (internal record of 2026-11-25: /xinclude and fxml via /xpath-fn).
          (dolist (m direct-must-not)
            (if (member m direct :test #'string=)
                (progn (incf fail)
                       (format t "~&  FAIL ~a must NOT name ~a in its own :depends-on but does~%" sys m))
                (incf pass)))
          (dolist (m must)
            (if (member m c :test #'string=)
                (incf pass)
                (progn (incf fail)
                       (format t "~&  FAIL ~a must depend on ~a and does not~%" sys m))))
          (dolist (m must-not)
            (if (member m c :test #'string=)
                (progn (incf fail)
                       (format t "~&  FAIL ~a must NOT depend on ~a but its closure reaches it~%" sys m))
                (incf pass))))))
    (values pass fail)))
