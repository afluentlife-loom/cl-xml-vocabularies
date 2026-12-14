;;;; compilation-report-tests.lisp — internal record of 2026-12-11's cells for the compilation report
;;;; (decisions of 2026-12-11, 2026-12-11, 2026-12-11): the WRITER (visibility, declared and hypothetical
;;;; posture and sweep, globals read, the greedy error set; the report valid against its
;;;; grammar and byte-identical for an unchanged stylesheet). Run by
;;;; %RUN-ENGINE-GAP-TESTS, so under the engine-gap-regressions label.

(in-package #:cl-xml-vocabularies/test)

(defparameter +plan-1038-stylesheet+
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'
                   xmlns:xs='http://www.w3.org/2001/XMLSchema'>
     <xsl:mode name='s' streamable='yes'/>
     <xsl:param name='p' select='1'/>
     <xsl:variable name='g' select='2'/>
     <xsl:template match='a' mode='s'><xsl:value-of select='.'/></xsl:template>
     <xsl:template match='a'><xsl:value-of select='following::*'/></xsl:template>
     <xsl:template match='b'><xsl:value-of select='$g + $p'/></xsl:template>
     <xsl:template name='main'><xsl:value-of select='$g'/></xsl:template>
     <xsl:function name='Q{urn:internal record of 2026-12-11}f' as='xs:integer'><xsl:sequence select='$g'/></xsl:function>
   </xsl:stylesheet>"
  "internal record of 2026-12-11's stylesheet: a rule of a mode declared streamable (consuming), a rule of the
   unnamed mode that is free-ranging, a rule and a named template reading globals, a
   function.")

(defun plan-1038-report (text &key (module "m.xsl"))
  "TEXT compiled with the report: (values compiled report-text)."
  (cl-xml-vocabularies/compilation-report:compile-with-report
   (xslt:parse-stylesheet-text text) :module module))

(defun plan-1038-line (report start)
  "The line of REPORT (its text) that begins, after its indentation, with START; NIL when
   none does. The report is canonical text, so a cell can name the line it expects."
  (find-if (lambda (l) (and (>= (length l) (length start)) (string= start l :end2 (length start))))
           (mapcar (lambda (line) (string-left-trim " " line))
                   (uiop:split-string report :separator '(#\Newline)))))

(defun test-plan-1038-writer ()
  "internal record of 2026-12-11 (decisions of 2026-12-11, 2026-12-11): the compilation report's WRITER. The report validates
   against compilation-report.rnc; it carries each component's visibility, declared and
   resolved, and its source; every template rule's posture and sweep, asked=\"declared\"
   for a rule of a mode declared streamable and asked=\"hypothetical\" otherwise — a
   hypothetical free-ranging rule compiles as before, where the same rule declared
   streamable is the compiler's XTSE3430; the globals each body reads; for a stylesheet
   that does not compile, its whole static-error set. DETERMINISM: the same report from
   two compiles, and from the stylesheet with its declarations in another order."
  (format t "~&--- internal record of 2026-12-11: the compilation report's writer ---~%")
  (multiple-value-bind (compiled report) (plan-1038-report +plan-1038-stylesheet+)
    (check "internal record of 2026-12-11 writer: the report validates against compilation-report.rnc"
           nil (cl-xml-vocabularies/compilation-report:report-problem report))
    (check "internal record of 2026-12-11 writer: a stylesheet with a hypothetical free-ranging rule compiles"
           t (and compiled t))
    (check "internal record of 2026-12-11 writer: the rule of the streamable mode is asked=declared, grounded and consuming"
           "<rule mode=\"Q{}s\" match=\"a\" asked=\"declared\" posture=\"grounded\" sweep=\"consuming\"></rule>"
           (plan-1038-line report "<rule mode=\"Q{}s\"")
           :test #'equal)
    (check "internal record of 2026-12-11 writer: the unnamed mode's rule is asked=hypothetical and free-ranging"
           '(t t)
           (let ((line (plan-1038-line report "<rule mode=\"#unnamed\" match=\"a\"")))
             (list (and (search "asked=\"hypothetical\"" line) t)
                   (and (search "sweep=\"free-ranging\"" line) t))))
    (check "internal record of 2026-12-11 writer: a rule's globals read, sorted"
           t (and (search "<reads name=\"Q{}g\"/><reads name=\"Q{}p\"/></rule>"
                          (plan-1038-line report "<rule mode=\"#unnamed\" match=\"b\""))
                  t))
    (check "internal record of 2026-12-11 writer: a named template's globals read"
           "<template name=\"Q{}main\"><reads name=\"Q{}g\"/></template>"
           (plan-1038-line report "<template name=\"Q{}main\"") :test #'equal)
    (check "internal record of 2026-12-11 writer: a function, unclassified, and what it reads"
           "<function name=\"Q{urn:internal record of 2026-12-11}f\" arity=\"0\" category=\"unclassified\"><reads name=\"Q{}g\"/></function>"
           (plan-1038-line report "<function ") :test #'equal)
    (check "internal record of 2026-12-11 writer: the globals, a param and a variable"
           '("<global name=\"Q{}g\" kind=\"variable\"></global>" "<global name=\"Q{}p\" kind=\"param\"></global>")
           (list (plan-1038-line report "<global name=\"Q{}g\"") (plan-1038-line report "<global name=\"Q{}p\""))
           :test #'equal)
    (check "internal record of 2026-12-11 writer: the aspects' anchors, from spec-queries"
           "<aspect name=\"sweep\" spec=\"xslt-30\" anchor=\"sweep\" section=\"19.6\"/>"
           (plan-1038-line report "<aspect name=\"sweep\"") :test #'equal)
    (check "internal record of 2026-12-11 writer: determinism — the same report from a second compile"
           report (nth-value 1 (plan-1038-report +plan-1038-stylesheet+)) :test #'string=)
    (check "internal record of 2026-12-11 writer: determinism — the same report with the declarations reordered"
           report
           (nth-value 1 (plan-1038-report
                         "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'
                                          xmlns:xs='http://www.w3.org/2001/XMLSchema'>
                            <xsl:function name='Q{urn:internal record of 2026-12-11}f' as='xs:integer'><xsl:sequence select='$g'/></xsl:function>
                            <xsl:template name='main'><xsl:value-of select='$g'/></xsl:template>
                            <xsl:template match='b'><xsl:value-of select='$g + $p'/></xsl:template>
                            <xsl:template match='a'><xsl:value-of select='following::*'/></xsl:template>
                            <xsl:template match='a' mode='s'><xsl:value-of select='.'/></xsl:template>
                            <xsl:variable name='g' select='2'/>
                            <xsl:param name='p' select='1'/>
                            <xsl:mode name='s' streamable='yes'/>
                          </xsl:stylesheet>"))
           :test #'string=))
  (multiple-value-bind (compiled report)
      (plan-1038-report "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>
                           <xsl:mode streamable='yes'/>
                           <xsl:template match='a'><xsl:value-of select='following::*'/></xsl:template>
                         </xsl:stylesheet>")
    (check "internal record of 2026-12-11 writer: the same free-ranging rule DECLARED streamable is the compiler's XTSE3430"
           '(nil t t)
           (list compiled
                 (and (plan-1038-line report "<package module=\"m.xsl\" status=\"static-errors\">") t)
                 (and (search "XTSE3430" report) t))))
  (let ((text "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>
                 <xsl:template match='a' priority='high'/>
                 <xsl:template match='b'><xsl:value-of select='$y'/></xsl:template>
               </xsl:stylesheet>"))
    (multiple-value-bind (compiled report) (plan-1038-report text)
      (check "internal record of 2026-12-11 writer: a stylesheet that does not compile gives its greedy error set, every code"
             (list nil
                   (sort (mapcar (lambda (e) (princ-to-string (first e)))
                                 (xslt:greedy-static-errors (xslt:parse-stylesheet-text text)))
                         #'string<)
                   nil)
             (list compiled
                   (mapcar (lambda (l) (let ((s (+ (search "code=\"" l) 6))) (subseq l s (position #\" l :start s))))
                           (remove-if-not (lambda (l) (search "<static-error code=\"" l))
                                          (uiop:split-string report :separator '(#\Newline))))
                   (cl-xml-vocabularies/compilation-report:report-problem report))
             :test #'equal)
      (check "internal record of 2026-12-11 writer: that set has more than the first error"
             t (> (count-if (lambda (l) (search "<static-error code=\"" l))
                            (uiop:split-string report :separator '(#\Newline)))
                  1))))
  (let ((xslt::*package-library* (make-hash-table :test 'equal)))
    (multiple-value-bind (lib lib-report)
        (plan-1038-report "<xsl:package name='urn:internal record of 2026-12-11:lib' package-version='1.0' version='3.0'
                                        xmlns:xsl='http://www.w3.org/1999/XSL/Transform'
                                        xmlns:l='urn:internal record of 2026-12-11:lib'>
                             <xsl:function name='l:one' visibility='final'><xsl:sequence select='1'/></xsl:function>
                             <xsl:function name='l:two' visibility='public'><xsl:sequence select='2'/></xsl:function>
                             <xsl:function name='l:three'><xsl:sequence select='3'/></xsl:function>
                           </xsl:package>"
                          :module "lib.xsl")
      (xslt::register-package lib)
      (check "internal record of 2026-12-11 writer: a package's components, declared and resolved visibility"
             '(t t t)
             (list (and (search "visibility=\"final\" declared=\"final\""
                                (plan-1038-line lib-report "<component kind=\"function\" name=\"Q{urn:internal record of 2026-12-11:lib}one\""))
                        t)
                   (and (search "visibility=\"public\" declared=\"public\""
                                (plan-1038-line lib-report "<component kind=\"function\" name=\"Q{urn:internal record of 2026-12-11:lib}two\""))
                        t)
                   (and (search "visibility=\"private\""
                                (plan-1038-line lib-report "<component kind=\"function\" name=\"Q{urn:internal record of 2026-12-11:lib}three\""))
                        t)))
      (let ((app-report (nth-value 1 (plan-1038-report
                                      "<xsl:package name='urn:internal record of 2026-12-11:app' version='3.0'
                                                    xmlns:xsl='http://www.w3.org/1999/XSL/Transform'
                                                    xmlns:l='urn:internal record of 2026-12-11:lib'>
                                         <xsl:use-package name='urn:internal record of 2026-12-11:lib' package-version='1.0'/>
                                         <xsl:template name='main' visibility='public'><xsl:sequence select='l:one()'/></xsl:template>
                                       </xsl:package>"
                                      :module "app.xsl"))))
        (check "internal record of 2026-12-11 writer: an accepted component's source is the package it came from"
               t (and (search "source=\"used:urn:plan-1038:lib\""
                              (or (plan-1038-line app-report "<component kind=\"function\" name=\"Q{urn:internal record of 2026-12-11:lib}one\"") ""))
                      t))
        (check "internal record of 2026-12-11 writer: the using package's report validates"
               nil (cl-xml-vocabularies/compilation-report:report-problem app-report))))))

(defun plan-1038-reference (body)
  "A reference document's text: BODY inside the reference root, version 0.1."
  (format nil "<reference xmlns='urn:cl-xml-vocabularies:compilation-reference' version='0.1'>~a</reference>" body))

(defun test-plan-1038-reference ()
  "internal record of 2026-12-11 (decision of 2026-12-11, provisional): the REFERENCE loader's tighten-only rule. A
   reference whose subsystems only tighten (or restate) their ancestors' limits loads; one
   whose child limit is looser than an ancestor's does NOT load, and its error names the
   limit — the subsystem, the aspect, both maxima and the ancestor — whether the ancestor
   is the parent, the root, or a grandparent the parent does not restate; a max its aspect
   cannot take, or a document outside reference.rnc, does not load either."
  (format t "~&--- internal record of 2026-12-11: the reference loader ---~%")
  (flet ((load-it (body) (cl-xml-vocabularies/compilation-report:load-reference (plan-1038-reference body)))
         (loosens (body)
           (handler-case
               (progn (cl-xml-vocabularies/compilation-report:load-reference (plan-1038-reference body))
                      :loaded)
             (cl-xml-vocabularies/compilation-report:reference-loosens (c)
               (list (cl-xml-vocabularies/compilation-report:reference-loosens-subsystem c)
                     (cl-xml-vocabularies/compilation-report:reference-loosens-aspect c)
                     (cl-xml-vocabularies/compilation-report:reference-loosens-child-max c)
                     (cl-xml-vocabularies/compilation-report:reference-loosens-ancestor c)
                     (cl-xml-vocabularies/compilation-report:reference-loosens-ancestor-max c)))))
         (invalid-p (body)
           (handler-case (progn (cl-xml-vocabularies/compilation-report:load-reference (plan-1038-reference body)) nil)
             (cl-xml-vocabularies/compilation-report:reference-invalid () t))))
    (check "internal record of 2026-12-11 reference: a tightening hierarchy loads"
           t (and (load-it "<limit aspect='globals-read' max='3'/><limit aspect='sweep' max='free-ranging'/>
                            <subsystem name='s' module='tools/'><limit aspect='globals-read' max='1'/><limit aspect='sweep' max='consuming'/>
                              <subsystem name='t' module='tools/x/'><limit aspect='sweep' max='motionless'/></subsystem></subsystem>")
                  t))
    (check "internal record of 2026-12-11 reference: a limit restated equal loads"
           t (and (load-it "<limit aspect='globals-read' max='3'/><subsystem name='s' module='a'><limit aspect='globals-read' max='3'/></subsystem>") t))
    (check "internal record of 2026-12-11 reference: a child looser than its parent does not load, the limit named"
           '("t" "public-components" "9" "s" "4")
           (loosens "<subsystem name='s' module='a'><limit aspect='public-components' max='4'/>
                       <subsystem name='t' module='a/b'><limit aspect='public-components' max='9'/></subsystem></subsystem>")
           :test #'equal)
    (check "internal record of 2026-12-11 reference: a child looser than the ROOT does not load (ancestor NIL, the root)"
           '("s" "globals-read" "5" nil "3")
           (loosens "<limit aspect='globals-read' max='3'/><subsystem name='s' module='a'><limit aspect='globals-read' max='5'/></subsystem>")
           :test #'equal)
    (check "internal record of 2026-12-11 reference: a grandchild looser than the root, the parent silent, does not load"
           '("t" "sweep" "free-ranging" nil "consuming")
           (loosens "<limit aspect='sweep' max='consuming'/><subsystem name='s' module='a'>
                       <subsystem name='t' module='a/b'><limit aspect='sweep' max='free-ranging'/></subsystem></subsystem>")
           :test #'equal)
    (check "internal record of 2026-12-11 reference: the refusal's message names the limit, the model and the decision"
           '(t t t)
           (let ((text (handler-case (progn (load-it "<limit aspect='sweep' max='consuming'/><subsystem name='s' module='a'><limit aspect='sweep' max='free-ranging'/></subsystem>") "")
                         (error (c) (princ-to-string c)))))
             (list (and (search "sweep max=\"free-ranging\"" text) t)
                   (and (search "XTSE3040" text) t)
                   (and (search "decision of 2026-12-11" text) t))))
    (check "internal record of 2026-12-11 reference: a sweep max that is no sweep does not load" t (invalid-p "<limit aspect='sweep' max='fast'/>"))
    (check "internal record of 2026-12-11 reference: a count max that is no count does not load" t (invalid-p "<limit aspect='globals-read' max='-1'/>"))
    (check "internal record of 2026-12-11 reference: an aspect outside the grammar does not load" t (invalid-p "<limit aspect='depth' max='1'/>"))))

(defun test-plan-1038-check ()
  "internal record of 2026-12-11 (decision of 2026-12-10): the CHECK, check.xsl run by the engine over a report and a
   reference. It gives OBSERVATIONS: an observation above the effective limit names its
   subject, what was observed, the limit and whether the rule's reach was declared or
   hypothetical; the rest are counted within. The effective limit is the tightest on the
   path from the root. It says no pass and no fail; the same inputs give the same
   observations; a reference that loosens is refused before anything is observed."
  (format t "~&--- internal record of 2026-12-11: the check ---~%")
  (let* ((report (nth-value 1 (plan-1038-report +plan-1038-stylesheet+ :module "tools/m.xsl")))
         (reference (plan-1038-reference
                     "<limit aspect='globals-read' max='1'/><limit aspect='sweep' max='free-ranging'/>
                      <subsystem name='tools' module='tools/'><limit aspect='sweep' max='consuming'/>
                        <limit aspect='public-components' max='100'/></subsystem>"))
         (observations (cl-xml-vocabularies/compilation-report:check-report report reference))
         (lines (mapcar (lambda (l) (string-trim " " l))
                        (uiop:split-string observations :separator '(#\Newline)))))
    (flet ((line (start) (find-if (lambda (l) (and (>= (length l) (length start)) (string= start l :end2 (length start))))
                                  lines)))
      (check "internal record of 2026-12-11 check: the hypothetical free-ranging rule is ABOVE the subsystem's sweep limit, asked=hypothetical"
             "<observation subsystem=\"tools\" aspect=\"sweep\" subject=\"tools/m.xsl rule #unnamed a\" asked=\"hypothetical\" observed=\"free-ranging\" reference=\"consuming\" relation=\"above\"/>"
             (line "<observation subsystem=\"tools\" aspect=\"sweep\"") :test #'equal)
      (check "internal record of 2026-12-11 check: the other rules are counted within"
             "<within subsystem=\"tools\" aspect=\"sweep\" reference=\"consuming\" count=\"2\"/>"
             (line "<within subsystem=\"tools\" aspect=\"sweep\"") :test #'equal)
      (check "internal record of 2026-12-11 check: the root's globals-read limit holds in the subsystem (the tightest on the path)"
             "<observation subsystem=\"tools\" aspect=\"globals-read\" subject=\"tools/m.xsl rule #unnamed b\" observed=\"2\" reference=\"1\" relation=\"above\"/>"
             (line "<observation subsystem=\"tools\" aspect=\"globals-read\"") :test #'equal)
      (check "internal record of 2026-12-11 check: a count within its limit is an observation, relation within"
             t (and (search "relation=\"within\"" (or (line "<observation subsystem=\"tools\" aspect=\"public-components\"") "")) t))
      (check "internal record of 2026-12-11 check: no verdict — neither pass nor fail is said (decision of 2026-12-10)"
             '(nil nil) (list (search "pass" observations) (search "fail" observations)))
      (check "internal record of 2026-12-11 check: the same report and reference give the same observations"
             observations (cl-xml-vocabularies/compilation-report:check-report report reference)
             :test #'string=)
      (check "internal record of 2026-12-11 check: a loosening reference is refused before any observation"
             :refused
             (handler-case (progn (cl-xml-vocabularies/compilation-report:check-report
                                   report (plan-1038-reference "<limit aspect='sweep' max='motionless'/><subsystem name='s' module='a'><limit aspect='sweep' max='consuming'/></subsystem>"))
                                  :observed)
               (cl-xml-vocabularies/compilation-report:reference-loosens () :refused))))))

(defparameter +plan-1066-map+
  "<map xmlns='urn:cl-xml-vocabularies:subsystem-map' version='0.3' status='found' engine='x' src-tree='y'>
  <levels version='0.3'>
    <level n='0' name='step' cycle='c' evidence='measured' set-by='evaluation'>
      <frame name='budget' where='w' reference='read' set-by='evaluation'>f</frame></level>
    <level n='2' name='evaluation' cycle='c' evidence='measured' set-by='image'>
      <frame name='own' where='w' reference='read' set-by='evaluation'>f</frame></level>
    <level n='5' name='image' cycle='c' evidence='read' set-by='build'/>
    <reorganisation cycle='c'>r</reorganisation>
  </levels>
  <subsystem name='s' home='src/s' members='5' public='4' final='1' stable='3' candidates='1' specials='0' owned='0'
             handed-in='0' unknown='0' abstract='0' overrides='0' stable-rule='fixture' promise-rule='fixture'>
    <door name='s::a' visibility='public' orientation='alloic' direction='gives' reach='members' stable='5'
          budget='tight' file='src/s/a.lisp'/>
    <door name='s::b' visibility='public' orientation='alloic' direction='gives' reach='members' budget='generous' file='src/s/b.lisp'/>
    <door name='s::d' visibility='final' orientation='alloic' direction='gives' reach='home' stable='5' promised='decision-0'
          budget='tight' file='src/s/d.lisp'/>
    <door name='s::e' visibility='public' orientation='alloic' direction='gives' reach='home' stable='5' promise='candidate'
          budget='tight' file='src/s/e.lisp'/>
    <door name='s::c' visibility='private' orientation='autic' budget='generous' file='src/s/c.lisp'/>
  </subsystem>
</map>"
  "internal record of 2026-12-12's fixture map, in map.rnc 0.3 (internal record of 2026-12-13): a stable door A relied on only inside its
   home (a tight budget, no promise asked), a public door B, a private member C; a door D a decision
   promised (final); a stable door E relied on from beyond its home (a promise candidate); and
   internal record of 2026-12-12's levels table, in which the step's frame is set from above and the evaluation's own
   frame from its own level.")

(defparameter +plan-1066-observation+
  "<observation xmlns='urn:cl-xml-vocabularies:subsystem-map' version='0.1' status='observed' engine='x'
             subsystem='s' type-rule='fixture'>
  <workload name='W1' cases='1' errors='0' unwatched-ms='1' watched-ms='1' ratio='1' door-calls='3'>w</workload>
  <door name='s::a' visibility='public' outside-callers='1' compile-reach='' crossed='evaluation'>
    <reads special='d::*context*' ownership='handed-in'/>
    <position index='0' workloads='3' join='string' optional='false' informative='true' proposal='string'>
      <seen workload='W1' calls='1' classes='simple-character-string'/></position>
    <position index='1' workloads='3' join='null' optional='false' informative='false'>
      <seen workload='W1' calls='1' classes='null'/></position>
    <position index='2' workloads='3' join='t' optional='false' informative='false'>
      <seen workload='W1' calls='1' classes='fixnum symbol'/></position>
    <work workload='W1' calls='1' steps-max='20000' steps-total='20000' bytes-max='10' bytes-total='10' ms-max='1' ms-total='1'
          ledger-calls='1' ledger-bytes-max='64' ledger-bytes-total='64'/>
  </door>
  <door name='s::b' visibility='public' outside-callers='1' compile-reach=''/>
  <door name='s::c' visibility='private' outside-callers='0' compile-reach=''>
    <position index='0' workloads='1' join='fixnum' optional='false' informative='true'>
      <seen workload='W1' calls='1' classes='fixnum'/></position>
    <work workload='W1' calls='1' steps-max='5' steps-total='5' bytes-max='10' bytes-total='10' ms-max='1' ms-total='1'/>
  </door>
</observation>"
  "internal record of 2026-12-12's fixture observation: A, crossed at the evaluation level, reads a handed-in special,
   has a proposal at 0, only NIL at 1 and an uninformative join at 2, too many calls and a few
   ledger bytes; B was never observed (internal record of 2026-12-13: unmeasured, not ready); C was seen though the map
   calls it private, and ran under no ledger.")

(defun test-plan-1066-check-map ()
  "internal record of 2026-12-12 (decision of 2026-12-12): the compilation report's check EXTENDED to a subsystem map,
   tools/perception/check-map.xsl, which imports check.xsl unchanged. For a compilation report it
   answers exactly as check.xsl; for a map and an observation it reports the comparison
   (convergence, divergence, absence), MIXING of the two budgets (slack inside a commitment,
   committing too early), the proposals and a frame's readiness — and no verdict."
  (format t "~&--- internal record of 2026-12-12: the check extended to a map ---~%")
  (unless (find-package "PERCEPTION-CHECK")
    (load (asdf:system-relative-pathname "cl-xml-vocabularies" "tools/perception/check-map.lisp")))
  (let* ((check-map (find-symbol "CHECK-MAP" "PERCEPTION-CHECK"))
         (check-report (find-symbol "CHECK-REPORT" "PERCEPTION-CHECK"))
         (profile "<profile xmlns='urn:cl-xml-vocabularies:subsystem-map' name='phone' version='0.1'
                     status='measurement-only' parent='development'>
                     <limit aspect='calls-per-call' max='10000'>s</limit>
                     <limit aspect='ledger-bytes-per-call' max='1048576'>b</limit>
                     <reported aspect='ms-per-call'>t</reported></profile>")
         (out (funcall check-map +plan-1066-observation+ +plan-1066-map+ :profile profile)))
    (flet ((has (s) (and (search s out) t)))
      (check "internal record of 2026-12-12 check-map: the door others rely on, seen, is a convergence" t
             (has "<door name=\"s::a\" map=\"public\" budget=\"tight\" relation=\"convergence\""))
      (check "internal record of 2026-12-12 check-map: the public door never seen is an absence" t
             (has "<door name=\"s::b\" map=\"public\" budget=\"generous\" relation=\"absence\""))
      (check "internal record of 2026-12-12 check-map: a door seen that the map calls private is a divergence" t
             (has "<door name=\"s::c\" map=\"private\" relation=\"divergence\""))
      (check "internal record of 2026-12-12 check-map: a final door reading a handed-in special is slack inside a commitment" t
             (has "<mixing kind=\"slack-inside-a-commitment\" door=\"s::a\" draws-on=\"d::*context*\""))
      (check "internal record of 2026-12-12 check-map: a final door's uninformative join is slack inside a commitment" t
             (has "<mixing kind=\"slack-inside-a-commitment\" door=\"s::a\" position=\"2\" join=\"t\""))
      (check "internal record of 2026-12-12 check-map: a final door with a position only ever NIL is committing too early" t
             (has "<mixing kind=\"committing-too-early\" door=\"s::a\" position=\"1\""))
      (check "internal record of 2026-12-12 check-map: an uninformative join is slack only, never also committing too early" nil
             (has "<mixing kind=\"committing-too-early\" door=\"s::a\" position=\"2\""))
      (check "internal record of 2026-12-12 check-map: a proposal is reported, never imposed" t
             (has "<proposal door=\"s::a\" position=\"0\" type=\"string\" workloads=\"3\"/>"))
      (check "internal record of 2026-12-12 check-map: a door's work above a frame's limit is an observation, above" t
             (has "<frame profile=\"phone\" door=\"s::a\" aspect=\"calls-per-call\" observed=\"20000\" limit=\"10000\" relation=\"above\"/>"))
      (check "internal record of 2026-12-13 check-map: ledger bytes are a limit in units of work" t
             (has "<frame profile=\"phone\" door=\"s::a\" aspect=\"ledger-bytes-per-call\" observed=\"64\" limit=\"1048576\" relation=\"within\"/>"))
      (check "internal record of 2026-12-13 check-map: time is reported beside, never a limit" '(t nil)
             (list (has "<reported profile=\"phone\" door=\"s::a\" aspect=\"ms-per-call\"")
                   (has "aspect=\"ms-per-call\" observed=\"1\" limit=")))
      (check "internal record of 2026-12-12 check-map: and readiness counts the limits within; a ledger never kept is unmeasured" t
             (has "<ready profile=\"phone\" door=\"s::c\" within=\"1\" of=\"2\" above=\"\" unmeasured=\"ledger-bytes-per-call\"/>"))
      (check "internal record of 2026-12-13 check-map: a door never observed is unmeasured, not ready" t
             (has "<ready profile=\"phone\" door=\"s::b\" within=\"0\" of=\"2\" above=\"\" unmeasured=\"calls-per-call ledger-bytes-per-call\"/>"))
      (check "internal record of 2026-12-12 check-map: no verdict — neither pass nor fail is said" '(nil nil)
             (list (search "pass" out) (search "fail" out)))
      (check "internal record of 2026-12-12 check-map: the same documents give the same observations" out
             (funcall check-map +plan-1066-observation+ +plan-1066-map+ :profile profile) :test #'string=))
    (let ((report (nth-value 1 (plan-1038-report +plan-1038-stylesheet+ :module "tools/m.xsl")))
          (reference (plan-1038-reference
                      "<limit aspect='globals-read' max='1'/><limit aspect='sweep' max='free-ranging'/>
                       <subsystem name='tools' module='tools/'><limit aspect='sweep' max='consuming'/></subsystem>")))
      (check "internal record of 2026-12-12 check-map: for a compilation report it answers exactly as check.xsl"
             (cl-xml-vocabularies/compilation-report:check-report report reference)
             (funcall check-report report reference) :test #'string=))))

(defun test-plan-1071-levels ()
  "internal record of 2026-12-12 (decisions of 2026-12-12, 2026-12-12): the map's control LEVELS and its words in another domain.
   The check names each door's level, reports a final door no level above accepted as a
   proposal, and a frame whose reference is set by its own level or a faster one; place-levels.xsl
   stamps a level on each special from its census role; map-to-lisp.xsl is a dictionary lookup
   that writes a word with no Common Lisp term as such."
  (format t "~&--- internal record of 2026-12-12: control levels and the map in Common Lisp's words ---~%")
  (unless (find-package "PERCEPTION-CHECK")
    (load (asdf:system-relative-pathname "cl-xml-vocabularies" "tools/perception/check-map.lisp")))
  (let* ((check-map (find-symbol "CHECK-MAP" "PERCEPTION-CHECK"))
         (place-levels (find-symbol "PLACE-LEVELS" "PERCEPTION-CHECK"))
         (map-to-lisp (find-symbol "MAP-TO-LISP" "PERCEPTION-CHECK"))
         (out (funcall check-map +plan-1066-observation+ +plan-1066-map+)))
    (flet ((has (s text) (and (search s text) t)))
      (check "internal record of 2026-12-13 levels: a door's comparison names the level it was crossed at, and its orientation" t
             (has "relation=\"convergence\" observed-calls=\"1\" crossed=\"evaluation\" orientation=\"alloic\" direction=\"gives\" reach=\"members\" stable=\"5\"" out))
      (check "internal record of 2026-12-13 orientation: a stable door relied on only inside its home asks no promise" '(t nil)
             (list (has "<reliance door=\"s::a\" reach=\"members\" stable=\"5\"" out)
                   (has "<promise door=\"s::a\"" out)))
      (check "internal record of 2026-12-13 orientation: a stable door relied on from beyond its home is a promise candidate" t
             (has "<promise door=\"s::e\" status=\"candidate\" reach=\"home\" stable=\"5\"" out))
      (check "internal record of 2026-12-13 orientation: a door a decision promised is final, neither candidate nor reliance" '(nil nil)
             (list (has "<promise door=\"s::d\" status=\"candidate\"" out) (has "<reliance door=\"s::d\"" out)))
      ;; internal record of 2026-12-13 (decision of 2026-12-13): a promised door is read against the evidence it was made on:
      ;; kept while it is relied on beyond its home and stable, at risk when either fails
      (check "internal record of 2026-12-13 promise: a promised door, relied on beyond its home and stable, is kept" t
             (has "<promise door=\"s::d\" status=\"kept\" promised=\"decision-0\" reach=\"home\" stable=\"5\"" out))
      (check "internal record of 2026-12-13 promise: the same door with its callers changed is at risk, still promised" t
             (has "<promise door=\"s::d\" status=\"at-risk\" promised=\"decision-0\""
                  (funcall check-map +plan-1066-observation+
                           (cl-ppcre:regex-replace "(name='s::d'[^>]*?) stable='5'" +plan-1066-map+ "\\1"))))
      (check "internal record of 2026-12-13 orientation: the doors counted autic, giving and taking" t
             (has "<orientation part=\"doors\" autic=\"1\" gives=\"4\" takes=\"0\" none=\"0\"/>" out))
      (check "internal record of 2026-12-12 levels: a frame set by its own level is a reference from below" t
             (has "<reference-from-below level=\"evaluation\" frame=\"own\" set-by=\"evaluation\" distance=\"0\"/>" out))
      (check "internal record of 2026-12-12 levels: a frame set from above is not" nil
             (has "frame=\"budget\"" out))
      (let ((placed (funcall place-levels
                             "<map xmlns='urn:cl-xml-vocabularies:subsystem-map' version='0.1' status='provisional' engine='x' src-tree='y'>
  <provisional>old</provisional>
  <subsystem name='s' home='src/s' members='1' public='1' final='1' specials='2' owned='1' handed-in='1' unknown='0' abstract='0' final-rule='r'>
    <door name='s::a' visibility='final' budget='tight' file='f'><caller name='t::x' file='src/t/x.lisp'/></door>
    <special name='s::*c*' role='context-field' access='bind' defined-in='src/s' ownership='owned' owner='src/s'><writer kind='definition' directory='src/s' count='1'/></special>
    <special name='o::*h*' role='extension-seam' access='read' defined-in='src/o' ownership='handed-in' owner='src/o src/s'><writer kind='definition' directory='src/o' count='1'/><writer kind='installer' directory='src/s' count='1'/></special>
    <special name='o::*x*' role='context-field' access='read' defined-in='src/o' ownership='handed-in' owner='src/o'><writer kind='definition' directory='src/o' count='1'/></special>
    <special name='s::*k*' role='compile-time' access='bind' defined-in='src/s' ownership='owned' owner='src/s'><writer kind='definition' directory='src/s' count='1'/></special>
  </subsystem>
</map>"
                             "<levels xmlns='urn:cl-xml-vocabularies:subsystem-map' version='0.2'>
  <level n='2' name='evaluation' cycle='c' evidence='measured' set-by='image'><role name='context-field' also='compilation'/></level>
  <level n='3' name='compilation' cycle='c' evidence='measured' set-by='image'><role name='compile-time'/></level>
  <reorganisation cycle='c'>r</reorganisation>
</levels>")))
        (check "internal record of 2026-12-12 place-levels: the provisional mark is gone" '(nil t)
               (list (has "provisional" placed) (has "version=\"0.3\" status=\"found\"" placed)))
        (check "internal record of 2026-12-12 place-levels: a special's level from its role, and where it also moves" '(t t)
               (list (has "level=\"evaluation\" also=\"compilation\"" placed)
                     (has "role=\"compile-time\" access=\"bind\" defined-in=\"src/s\" ownership=\"owned\" owner=\"src/s\" orientation=\"autic\" level=\"compilation\">" placed)))
        (check "internal record of 2026-12-13 place-levels: the finder's final is evidence: public, stable, no level, a promise candidate when relied on beyond its home" '(t nil)
               (list (has "<door name=\"s::a\" visibility=\"public\" orientation=\"alloic\" direction=\"gives\" reach=\"home\" stable=\"5\" promise=\"candidate\" budget=\"tight\" file=\"f\">" placed)
                     (has "file=\"f\" level=" placed)))
        (check "internal record of 2026-12-13 place-levels: a hook declared elsewhere and installed here overrides it, and gives" t
               (has "owner=\"src/o src/s\" visibility=\"overrides\" orientation=\"alloic\" direction=\"gives\"" placed))
        (check "internal record of 2026-12-13 place-levels: a special handed in takes" t
               (has "name=\"o::*x*\" role=\"context-field\" access=\"read\" defined-in=\"src/o\" ownership=\"handed-in\" owner=\"src/o\" orientation=\"alloic\" direction=\"takes\"" placed))
        (let ((lisp (funcall map-to-lisp placed)))
          (check "internal record of 2026-12-12 map-to-lisp: public is an external symbol, final and orientation have no term" '(t t t)
                 (list (has "<symbol name=\"s::a\" status=\"external symbol (EXPORT)\"" lisp)
                       (has "concept=\"visibility\" xslt=\"final\" lisp=\"no term\"" lisp)
                       (has "concept=\"orientation\" xslt=\"alloic\" lisp=\"no term\"" lisp)))
          (check "internal record of 2026-12-12 map-to-lisp: a special's level in Lisp's words" t
                 (has "set=\"dynamic extent: a LET binding of a special variable\"" lisp))
          (check "internal record of 2026-12-12 map-to-lisp: the same map gives the same words" lisp
                 (funcall map-to-lisp placed) :test #'string=)))
      ;; internal record of 2026-12-13: a DECLARED subsystem reads overrides against its one self (each writer's
      ;; SELF), not the home directory: an installer in the home directory that is not part of
      ;; the self does not make the hook the subsystem's override
      (let ((placed (funcall place-levels
                             "<map xmlns='urn:cl-xml-vocabularies:subsystem-map' version='0.1' status='provisional' engine='x' src-tree='y'>
  <subsystem name='s' home='src/s' members='1' public='1' final='0' specials='2' owned='0' handed-in='2' unknown='0' abstract='0' final-rule='r'>
    <declared rule='r'><seed name='s::a' file='src/s/a.lisp'/></declared>
    <door name='s::a' visibility='public' budget='generous' file='src/s/a.lisp'><caller name='s::y' file='src/s/y.lisp'/></door>
    <special name='o::*h*' role='extension-seam' access='read' defined-in='src/o' ownership='handed-in' owner='src/o src/s'><writer kind='definition' directory='src/o' count='1' self='outside'/><writer kind='installer' directory='src/s' count='1' self='outside'/></special>
    <special name='o::*g*' role='extension-seam' access='read' defined-in='src/o' ownership='handed-in' owner='src/o src/s'><writer kind='definition' directory='src/o' count='1' self='outside'/><writer kind='installer' directory='src/s' count='1' self='inside'/></special>
  </subsystem>
</map>"
                             "<levels xmlns='urn:cl-xml-vocabularies:subsystem-map' version='0.2'>
  <level n='5' name='image' cycle='c' evidence='read' set-by='build'><role name='extension-seam'/></level>
  <reorganisation cycle='c'>r</reorganisation>
</levels>")))
        (check "internal record of 2026-12-13 place-levels: a declared subsystem keeps its declaration" t
               (has "<declared rule=\"r\"><seed name=\"s::a\" file=\"src/s/a.lisp\"/></declared>" placed))
        (check "internal record of 2026-12-13 place-levels: declared, an installer in the home but outside the self is no override; one inside is" '(nil t)
               (list (has "name=\"o::*h*\" role=\"extension-seam\" access=\"read\" defined-in=\"src/o\" ownership=\"handed-in\" owner=\"src/o src/s\" visibility=\"overrides\"" placed)
                     (has "name=\"o::*g*\" role=\"extension-seam\" access=\"read\" defined-in=\"src/o\" ownership=\"handed-in\" owner=\"src/o src/s\" visibility=\"overrides\" orientation=\"alloic\" direction=\"gives\"" placed))))
      ;; internal record of 2026-12-13 (decision of 2026-12-13): a CANDIDATE (the declaration's status) is read against its
      ;; self as a declared subsystem is, and keeps the mark that it is not declared
      (let ((placed (funcall place-levels
                             "<map xmlns='urn:cl-xml-vocabularies:subsystem-map' version='0.1' status='provisional' engine='x' src-tree='y'>
  <subsystem name='s' home='src/s' members='1' public='1' final='0' specials='1' owned='0' handed-in='1' unknown='0' abstract='0' final-rule='r'>
    <declared status='candidate' rule='r'><seed name='s::a' file='src/s/a.lisp'/></declared>
    <door name='s::a' visibility='public' budget='generous' file='src/s/a.lisp'><caller name='s::y' file='src/s/y.lisp'/></door>
    <special name='o::*g*' role='extension-seam' access='set' defined-in='src/o' ownership='handed-in' owner='src/o src/s'><writer kind='definition' directory='src/o' count='1' self='outside'/><writer kind='installer' directory='src/s' count='1' self='inside'/></special>
  </subsystem>
</map>"
                             "<levels xmlns='urn:cl-xml-vocabularies:subsystem-map' version='0.2'>
  <level n='5' name='image' cycle='c' evidence='read' set-by='build'><role name='extension-seam'/></level>
  <reorganisation cycle='c'>r</reorganisation>
</levels>")))
        (check "internal record of 2026-12-13 place-levels: a candidate keeps its status and reads overrides against its self" '(t t)
               (list (has "<declared status=\"candidate\" rule=\"r\">" placed)
                     (has "name=\"o::*g*\" role=\"extension-seam\" access=\"set\" defined-in=\"src/o\" ownership=\"handed-in\" owner=\"src/o src/s\" visibility=\"overrides\" orientation=\"alloic\" direction=\"gives\"" placed)))))))
