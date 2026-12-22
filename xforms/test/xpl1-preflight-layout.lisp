;;;; xforms/test/xpl1-preflight-layout.lisp — the pre-flight layout estimate,
;;;; the compact row style and the pager (xforms/emit/preflight.xsl,
;;;; form-layout.xsl, pager.xsl; data/layout-metrics.xml):
;;;;   1. THE METRICS ARE DATA — the table is valid against its grammar and
;;;;      every value names a declared source; a device's report overlaid on
;;;;      it moves the estimate by exactly what it changes (no code change);
;;;;   2. THE ROW STYLE PER CONTROL KIND — beside for a short value, above
;;;;      for a long one, the author's xfl:above / xfl:beside winning, as
;;;;      every emitter reports it;
;;;;   3. A LONG FORM MUST PAGE — 24 short inputs in a group overflow every
;;;;      portrait cell; paged, every step fits, the model is the source's
;;;;      node for node, the form compiles and runs (Next and Back toggle the
;;;;      steps), the uikit emitter makes the steps navigation, and ibtool
;;;;      compiles it (live, where xcrun finds ibtool);
;;;;   4. THE AUTHOR'S PREFERENCE — xfl:scroll is honoured: one page, and a
;;;;      warning per cell naming the device class and the hidden controls;
;;;;   5. THE KEYBOARD — a field focused low on an iPhone is scrolled above
;;;;      the keyboard, and what is under the keyboard then is named.
;;;; The shop and booking programs' cells are OU1's (they are OpenUI Lang).

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xpl1-parse (text) (nav:parse-xml (coerce text '(simple-array character (*)))))

(defun xpl1-long-form-text (&key (n 24) appearance)
  "N short inputs and a submit in one group (APPEARANCE on it, e.g.
   \"xfl:scroll\"), over one instance."
  (progn
   (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:xfl='urn:cl-xml-vocabularies:xforms-layout'><h:head><h:title>Long</h:title><xf:model><xf:instance><d xmlns=''>~{<f~d/>~}</d></xf:instance><xf:submission id='s'/></xf:model></h:head><h:body><xf:group id='card'~@[ appearance='~a'~]><xf:label>Survey</xf:label>~{<xf:input id='f~d' ref='f~:*~d'><xf:label>Field ~:*~d</xf:label></xf:input>~}<xf:submit id='go' submission='s'><xf:label>Send</xf:label></xf:submit></xf:group></h:body></h:html>"
           (loop for i from 1 to n collect i) appearance (loop for i from 1 to n collect i))))

(defun xpl1-long-form (&rest keys)
  "XPL1-LONG-FORM-TEXT, parsed."
  (xpl1-parse (apply #'xpl1-long-form-text keys)))

(defun xpl1-elements (node name)
  "Every element named NAME under NODE, in document order."
  (let ((out '()))
    (labels ((walk (n)
               (when (and (eq (nav:node-type n) :element) (string= (nav:local-name n) name)) (push n out))
               (mapc #'walk (nav:child-nodes n))))
      (walk node))
    (nreverse out)))

(defun xpl1-attr (e name) (xf::attr e name))

(defun xpl1-model-text (text)
  "The xf:model element of the document TEXT, with the two things a
   serializer may choose differently made one: the quote character, and a
   redundant xmlns='' (no default namespace is in scope to undeclare). What
   is left is the model's nodes; paging must not move them."
  (let ((m (cl-ppcre:scan-to-strings "(?s)<xf:model[ >].*</xf:model>" text)))
    (and m (substitute #\" #\' (cl-ppcre:regex-replace-all " xmlns=(''|\"\")" m "")))))

(defun xpl1-cells (estimate)
  "(SCENE CLASS ORIENTATION FITS) per viewport of ESTIMATE."
  (loop for s in (xpl1-elements estimate "scene")
        append (loop for v in (xf::named-children s "viewport")
                     collect (list (xpl1-attr s "id") (xpl1-attr v "class") (xpl1-attr v "orientation")
                                   (xpl1-attr v "fits")))))

;;; ── the row-style probe ──────────────────────────────────────────────

(defparameter +xpl1-rows-form+
  "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:xfl='urn:cl-xml-vocabularies:xforms-layout'><h:head><xf:model><xf:instance><d xmlns=''><t/><n>1</n></d></xf:instance><xf:submission id='s'/></xf:model></h:head><h:body>
<xf:input id='short' ref='t'><xf:label>Name</xf:label></xf:input>
<xf:input id='long' ref='t'><xf:label>Your preferred name for letters</xf:label></xf:input>
<xf:input id='forced' ref='t' appearance='xfl:above'><xf:label>Name</xf:label></xf:input>
<xf:secret id='pw' ref='t'><xf:label>Password</xf:label></xf:secret>
<xf:textarea id='notes' ref='t'><xf:label>Notes</xf:label></xf:textarea>
<xf:output id='shown' ref='t'><xf:label>Total</xf:label></xf:output>
<xf:output id='bare' ref='t'/>
<xf:output id='stacked' ref='t' appearance='xfl:above'><xf:label>Total</xf:label></xf:output>
<xf:range id='n' ref='n' start='1' end='5' step='1'><xf:label>N</xf:label></xf:range>
<xf:select1 id='two' ref='t'><xf:label>Item</xf:label><xf:item><xf:label>Tea</xf:label><xf:value>tea</xf:value></xf:item><xf:item><xf:label>Coffee</xf:label><xf:value>coffee</xf:value></xf:item></xf:select1>
<xf:select1 id='five' ref='t'><xf:label>Size</xf:label><xf:item><xf:label>Extra small</xf:label><xf:value>xs</xf:value></xf:item><xf:item><xf:label>Small</xf:label><xf:value>s</xf:value></xf:item><xf:item><xf:label>Medium</xf:label><xf:value>m</xf:value></xf:item><xf:item><xf:label>Large</xf:label><xf:value>l</xf:value></xf:item><xf:item><xf:label>Extra large</xf:label><xf:value>xl</xf:value></xf:item></xf:select1>
<xf:trigger id='go'><xf:label>Go</xf:label></xf:trigger>
<xf:submit id='send' submission='s'><xf:label>Send</xf:label></xf:submit>
<xf:group id='g'><xf:label>G</xf:label></xf:group>
</h:body></h:html>"
  "One of each row-style case: a short and a long label, the author's
   xfl:above, a bare output, a segmented control of two short items and of
   five long ones.")

(defparameter +xpl1-rows+
  '(("short" "beside") ("long" "above") ("forced" "above") ("pw" "beside") ("notes" "above")
    ("shown" "beside") ("bare" "value") ("stacked" "above") ("n" "above") ("two" "beside")
    ("five" "above") ("go" "button") ("send" "button") ("g" "section"))
  "Each probe element's row style (form-layout.xsl's header, per kind).")

(defun xpl1-report-rows (text)
  "(KEY ROW) of an emitter's conformance report TEXT."
  (mapcar (lambda (e) (list (xpl1-attr e "key") (xpl1-attr e "row")))
          (xpl1-elements (xpl1-parse text) "element")))

;;; ── balanced steps; a cell no step can fit (internal record of 2026-12-16) ────────────────

(defun xpl1-flat-form (&key (n 24))
  "N short inputs and a submit straight in the body, no group: the greedy
   cut left the submit alone in a last step."
  (xpl1-parse
   (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms'><h:head><h:title>Flat</h:title><xf:model><xf:instance><d xmlns=''>~{<f~d/>~}</d></xf:instance><xf:submission id='s'/></xf:model></h:head><h:body>~{<xf:input id='f~d' ref='f~:*~d'><xf:label>Field ~:*~d</xf:label></xf:input>~}<xf:submit id='go' submission='s'><xf:label>Send</xf:label></xf:submit></h:body></h:html>"
           (loop for i from 1 to n collect i) (loop for i from 1 to n collect i))))

(defun xpl1-sections-form (&key (groups 8) (each 3))
  "A card of GROUPS sections of EACH short inputs, and a submit."
  (xpl1-parse
   (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms'><h:head><h:title>Sections</h:title><xf:model><xf:instance><d xmlns=''>~{<f~d/>~}</d></xf:instance><xf:submission id='s'/></xf:model></h:head><h:body><xf:group id='card'><xf:label>Survey</xf:label>~{~a~}<xf:submit id='go' submission='s'><xf:label>Send</xf:label></xf:submit></xf:group></h:body></h:html>"
           (loop for i from 1 to (* groups each) collect i)
           (loop for g from 1 to groups
                 collect (format nil "<xf:group id='s~d'><xf:label>Section ~d</xf:label>~{<xf:input id='f~d' ref='f~:*~d'><xf:label>Field ~:*~d</xf:label></xf:input>~}</xf:group>"
                                 g g (loop for i from (1+ (* (1- g) each)) to (* g each) collect i))))))

(defun xpl1-plan-steps (form &rest keys)
  "FORM's paging plan (KEYS to the estimate): (PAGES CUT UNITS-PER-STEP
   KEYS-PER-STEP)."
  (let* ((plan (xf::estimate-plan (apply #'xf:estimate-layout (xf:compile-form form) keys)))
         (pages (xf::named-children plan "page")))
    (list (xpl1-attr plan "pages") (xpl1-attr plan "cut")
          (mapcar (lambda (p) (length (xf::named-children p "unit"))) pages)
          (mapcar (lambda (p) (mapcar (lambda (u) (xpl1-attr u "key")) (xf::named-children p "unit"))) pages))))

(defparameter +xpl1-sideways+ '(("iphone" . "portrait") ("iphone" . "landscape"))
  "An iPhone upright and held sideways, both declared cells to fit.")

(defun xpl1-stacked-form (&key (n 24))
  "N inputs whose labels are 20 characters or more (each row stacks, the
   label above the field: 74 points on uikit) and a submit, in one group.
   On an iPhone held sideways a step would hold two such rows, not three."
  (xpl1-parse
   (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms'><h:head><h:title>Stacked</h:title><xf:model><xf:instance><d xmlns=''>~{<f~d/>~}</d></xf:instance><xf:submission id='s'/></xf:model></h:head><h:body><xf:group id='card'><xf:label>Survey</xf:label>~{<xf:input id='f~d' ref='f~:*~d'><xf:label>A long question, number ~:*~d</xf:label></xf:input>~}<xf:submit id='go' submission='s'><xf:label>Send</xf:label></xf:submit></xf:group></h:body></h:html>"
           (loop for i from 1 to n collect i) (loop for i from 1 to n collect i))))

(defun xpl1-steps-cells ()
  "The count of steps, then an even cut; a step charged what the fit test
   counts; a cell where a step would hold fewer than three units scrolls."
  ;; balanced: the count is the greedy one, the cut spreads the units
  (xi2-check "xpl1 balanced steps: 24 inputs and a submit in no group, 4 steps of 6 or 7 units, no step holding the submit alone"
             '("4" "balanced" (6 6 7 6))
             (lambda () (subseq (xpl1-plan-steps (xpl1-flat-form)) 0 3)))
  (xi2-check "xpl1 balanced steps: the long card, 3 steps, their counts within one of each other, every step fitting"
             '("3" "balanced" t nil)
             (lambda ()
               (destructuring-bind (pages cut counts keys) (xpl1-plan-steps (xpl1-long-form))
                 (declare (ignore keys))
                 (list pages cut (<= (- (reduce #'max counts) (reduce #'min counts)) 1)
                       (xf:estimate-overflows (xf:layout-verdict-estimate (xf:fit-form (xpl1-long-form))))))))
  (xi2-check "xpl1 balanced steps: sections are units, never split: 8 sections of 3 and a submit, each step whole sections, the submit not alone"
             '(t t)
             (lambda ()
               (destructuring-bind (pages cut counts keys) (xpl1-plan-steps (xpl1-sections-form))
                 (declare (ignore pages cut counts))
                 (list (every (lambda (k) (or (equal k "go") (eql 0 (search "s" k)))) (reduce #'append keys))
                       (> (length (car (last keys))) 1)))))
  ;; a step is charged what the fit test counts: not the version block, not the scene's bottom margin
  (xi2-check "xpl1 a step's budget counts what the fit test counts: the scene's top, the card's heading, a Next (149; 116 with no card), not the version block or the scene's bottom margin"
             '("149" "116")
             (lambda () (mapcar (lambda (form) (xpl1-attr (xf::estimate-plan (xf:estimate-layout (xf:compile-form form))) "fixed"))
                                (list (xpl1-long-form) (xpl1-flat-form)))))
  (xi2-check "xpl1 three units a step: an iPhone held sideways holds three short inputs a step, so the long card is paged for it (9 steps, none of fewer than two), every step fitting both cells"
             '(9 (:layout-paged) nil t)
             (lambda ()
               (let ((v (xf:fit-form (xpl1-long-form) :fit +xpl1-sideways+)))
                 (list (xf:layout-verdict-pages v) (mapcar #'first (xf:layout-verdict-warnings v))
                       (xf:estimate-overflows (xf:layout-verdict-estimate v))
                       (every (lambda (n) (>= n 2)) (third (xpl1-plan-steps (xpl1-long-form) :fit +xpl1-sideways+)))))))
  (xi2-check "xpl1 three units a step: a card that fits upright but not sideways is paged for the sideways iPhone"
             '(3 (:layout-paged) nil)
             (lambda ()
               (let ((v (xf:fit-form (xpl1-long-form :n 6) :fit +xpl1-sideways+)))
                 (list (xf:layout-verdict-pages v) (mapcar #'first (xf:layout-verdict-warnings v))
                       (xf:estimate-overflows (xf:layout-verdict-estimate v))))))
  ;; a cell where a step would hold fewer than three units: rows that stack, an iPhone held sideways
  (xi2-check "xpl1 fewer than three units a step: an iPhone held sideways is named in the plan for stacked rows (its room less than a step's chrome and three shortest units)"
             '(("iphone" "landscape" "3" t))
             (lambda ()
               (mapcar (lambda (s) (list (xpl1-attr s "class") (xpl1-attr s "orientation") (xpl1-attr s "fewest")
                                         (< (read-from-string (xpl1-attr s "room"))
                                            (+ (read-from-string (xpl1-attr s "chrome")) (read-from-string (xpl1-attr s "least"))))))
                       (xf::named-children (xf::estimate-plan (xf:estimate-layout (xf:compile-form (xpl1-stacked-form)) :fit +xpl1-sideways+))
                                           "scroll-in-step"))))
  (xi2-check "xpl1 fewer than three units a step: it does not decide the paging; the steps are the upright iPhone's, and one warning (scroll in each step) names it"
             '(4 (:layout-paged :layout-scroll-in-step) t nil)
             (lambda ()
               (let ((v (xf:fit-form (xpl1-stacked-form) :fit +xpl1-sideways+)))
                 (list (xf:layout-verdict-pages v) (mapcar #'first (xf:layout-verdict-warnings v))
                       (and (search "an iPhone in landscape" (second (second (xf:layout-verdict-warnings v)))) t)
                       (remove-if-not (lambda (o) (equal (third o) "portrait"))
                                      (xf:estimate-overflows (xf:layout-verdict-estimate v)))))))
  (xi2-check "xpl1 fewer than three units a step: a form that fits every other cell is not paged for it, only warned of"
             '(1 (:layout-scroll-in-step))
             (lambda ()
               (let ((v (xf:fit-form (xpl1-stacked-form :n 6) :fit +xpl1-sideways+)))
                 (list (xf:layout-verdict-pages v) (mapcar #'first (xf:layout-verdict-warnings v)))))))

;;; ── the suite ────────────────────────────────────────────────────────

(defun test-xquery-reader-xpl1-preflight-layout ()
  "The pre-flight layout estimate, the compact row style and the pager."
  (format t "~%--- XPL1: the pre-flight layout estimate, the row style, the pager ---~%")
  ;; 1. the metrics are data
  (let ((metrics (xf:layout-metrics)))
    (xi2-check "xpl1 metrics: the table is valid against data/layout-metrics.rnc"
               t (lambda ()
                   (let ((grammar (cl-xml-vocabularies/relaxng::compile-compact
                                   (uiop:read-file-string
                                    (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "data/layout-metrics.rnc")))))
                     (and (cl-xml-vocabularies/relaxng:validate grammar (nav:document-element metrics)) t))))
    (xi2-check "xpl1 metrics: every value names a declared source"
               '() (lambda ()
                     (let ((ids (mapcar (lambda (s) (xpl1-attr s "id")) (xpl1-elements metrics "source"))))
                       (loop for name in '("device" "inset" "navigation-bar" "keyboard" "metric")
                             append (loop for e in (xpl1-elements metrics name)
                                          unless (member (xpl1-attr e "source") ids :test #'equal)
                                            collect (list name (xpl1-attr e "source")))))))
    (let* ((ir (xf:compile-form (xpl1-long-form :n 3)))
           (base (xf:estimate-layout ir :metrics metrics))
           (report (xpl1-parse "<layout-metrics version='1'><source id='an-ipad' kind='device-report' reported-by='a test'>A row measured 50 points.</source><target name='uikit'><metric name='row-line' value='50' source='an-ipad'/></target></layout-metrics>"))
           (reported (xf:estimate-layout ir :metrics metrics :reports report)))
      (xi2-check "xpl1 a device report replaces a value: row-line 44 to 50 moves the content by 6 per beside row (3 rows: 18), no code change"
                 18 (lambda ()
                      (flet ((content (e) (read-from-string (xpl1-attr (first (xpl1-elements e "scene")) "content"))))
                        (- (content reported) (content base)))))))
  ;; 2. the row style per control kind, as each emitter reports it
  (let ((ir (xf:compile-form (xpl1-parse +xpl1-rows-form+))))
    (dolist (target '(:uikit :html :swiftui))
      (let ((target target))
        (xi2-check (format nil "xpl1 row style per kind, as the ~(~a~) emitter reports it" target)
                   +xpl1-rows+
                   (lambda ()
                     (let ((rows (xpl1-report-rows (ecase target
                                                     (:uikit (xf:emit-uikit ir :output :conformance))
                                                     (:html (xf:emit-html ir :part :conformance))
                                                     (:swiftui (xf:emit-swiftui ir :part :conformance))))))
                       (mapcar (lambda (r) (or (find (first r) rows :key #'first :test #'equal) (list (first r) nil)))
                               +xpl1-rows+)))))))
  ;; the uikit storyboard draws them so: a beside row is one line of at least 44 points
  (let* ((ir (xf:compile-form (xpl1-parse +xpl1-rows-form+)))
         (board (xpl1-parse (xf:emit-uikit ir :remote-name "rows"))))
    (xi2-check "xpl1 uikit: a line (label and value side by side, at least 44 points) for each beside and value row, none for an above row"
               '("xf-short-line" "xf-pw-line" "xf-shown-line" "xf-bare-line" "xf-two-line")
               (lambda () (remove-if-not (lambda (id) (and id (cl-ppcre:scan "-line$" id)))
                                         (mapcar (lambda (e) (xpl1-attr e "id")) (xpl1-elements board "stackView")))))
    (host-check (xuk1-ibtool-absent) "xpl1 uikit live: ibtool compiles the compact rows, no error or warning"
                '(0 "") (lambda () (xuk1-ibtool (xf:emit-uikit ir :remote-name "rows")))))
  ;; 3. a long form must page
  (let* ((form (xpl1-long-form))
         (verdict (xf:fit-form form))
         (paged (xf:layout-verdict-form verdict)))
    (xi2-check "xpl1 long form: unpaged, it overflows every portrait cell it must fit"
               '(("iphone" "portrait") ("ipad-mini" "portrait") ("ipad" "portrait"))
               (lambda () (mapcar (lambda (o) (list (second o) (third o)))
                                  (xf:estimate-overflows (xf:layout-verdict-before verdict)))))
    (xi2-check "xpl1 long form: paged into 3 steps (the fewest that fit an iPhone in portrait), every step fitting every cell it must"
               '(3 nil (:layout-paged))
               (lambda () (list (xf:layout-verdict-pages verdict)
                                (xf:estimate-overflows (xf:layout-verdict-estimate verdict))
                                (mapcar #'first (xf:layout-verdict-warnings verdict)))))
    (xi2-check "xpl1 long form: the model is the source's, node for node (the serializer's quotes aside)"
               t (lambda () (let ((m (xpl1-model-text (xpl1-long-form-text))))
                              (and m (equal m (xpl1-model-text (xf:layout-verdict-text verdict)))))))
    (xi2-check "xpl1 long form: one switch of three cases, Next on all but the last, Back (sr:back) on all but the first"
               '(1 3 ("xfl-next-1" "xfl-next-2") ("xfl-back-2" "xfl-back-3"))
               (lambda ()
                 (let ((triggers (mapcar (lambda (e) (xpl1-attr e "id")) (xpl1-elements paged "trigger"))))
                   (list (length (xpl1-elements paged "switch")) (length (xpl1-elements paged "case"))
                         (remove-if-not (lambda (id) (search "next" id)) triggers)
                         (remove-if-not (lambda (id) (search "back" id)) triggers)))))
    (xi2-check "xpl1 long form: the paged form runs; Next shows step 2, Back step 1"
               '("xfl-step-1" "xfl-step-2" "xfl-step-1")
               (lambda ()
                 (let ((fm (xf:make-form-model paged)))
                   (flet ((step-now ()
                            (let ((c (gethash (list "xfl-steps") (xf::form-model-selected-cases fm))))
                              (if c (xpl1-attr c "key") "xfl-step-1"))))
                     (let ((a (step-now)))
                       (xf:form-model-activate fm :id "xfl-next-1")
                       (let ((b (step-now)))
                         (xf:form-model-activate fm :id "xfl-back-2")
                         (list a b (step-now))))))))
    (let ((board (xf:emit-uikit (xf:compile-form paged) :remote-name "long" :title "Long" :version "long 1")))
      (xi2-check "xpl1 long form: the uikit emitter draws the steps as navigation, a scene per step"
                 '("Form-xfl-step-1" "Form-xfl-step-2" "Form-xfl-step-3")
                 (lambda () (mapcar (lambda (e) (xpl1-attr e "storyboardIdentifier"))
                                    (xpl1-elements (xpl1-parse board) "viewController"))))
      (host-check (xuk1-ibtool-absent) "xpl1 long form live: ibtool compiles the paged storyboard, no error or warning"
                  '(0 "") (lambda () (xuk1-ibtool board)))))
  ;; 4. the author's preference: scroll
  (let ((verdict (xf:fit-form (xpl1-long-form :appearance "xfl:scroll"))))
    (xi2-check "xpl1 xfl:scroll honoured: one page, a warning per cell naming the class and the first control below the fold"
               '(1 ((:layout-overflow "an iPhone" "f12") (:layout-overflow "an iPad mini" "f17") (:layout-overflow "an iPad" "f18")))
               (lambda ()
                 (list (xf:layout-verdict-pages verdict)
                       (mapcar (lambda (w)
                                 (list (first w)
                                       (cl-ppcre:scan-to-strings "an iPad mini|an iPad|an iPhone" (second w))
                                       (let ((at (search "below the fold: " (second w))))
                                         (subseq (second w) (+ at 16) (position #\, (second w) :start at)))))
                               (xf:layout-verdict-warnings verdict))))))
  ;; 5. the keyboard
  (let ((ir (xf:compile-form (xpl1-long-form :n 12))))
    (xi2-check "xpl1 keyboard: f10 focused on an iPhone in portrait is under the keyboard until scrolled; scrolled above it, f11, f12 and Send are covered; on an iPad in portrait f10 is never covered, only Send is"
               '(("iphone" "portrait" ("f11" "f12" "go") t) ("ipad" "portrait" ("go") nil))
               (lambda ()
                 (remove-if-not (lambda (c) (and (member (first c) '("iphone" "ipad") :test #'equal)
                                                 (equal (second c) "portrait")))
                                (xf:controls-under-keyboard ir "f10")))))
  ;; 6. the count of steps, then an even cut; a step charged what the fit
  ;;    test counts; three units a step, or scroll
  (xpl1-steps-cells))
