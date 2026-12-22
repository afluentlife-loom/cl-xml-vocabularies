;;;; xforms/src/layout.lisp — THE PRE-FLIGHT LAYOUT ESTIMATE's door, and the
;;;; pager: a form that will not fit its device is caught here, at compile or
;;;; save, and paged into steps (or, when its author asked to scroll,
;;;; warned of) before it reaches a device.
;;;;
;;;; The work is XSLT beside the emitters, so any XSLT 3.0 processor can do
;;;; it: emit/preflight.xsl estimates a compiled form's height per device
;;;; class from the metrics table (data/layout-metrics.xml, every value with
;;;; its source; a device's report, in the same shape, replaces any of them);
;;;; emit/pager.xsl rewrites a form's UI into one switch of steps, its model
;;;; untouched. This file runs them on this engine and reads their answers.
;;;;
;;;; The estimate is a guess made before the form is sent; the device is the
;;;; authority (the catalogue's "The native client draws, measures and lays
;;;; out"). Its answers are named as estimates everywhere they are shown.

(in-package #:cl-xml-vocabularies-xforms)

(defun layout-metrics-path ()
  "The metrics the estimate reads, xforms/data/layout-metrics.xml."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "data/layout-metrics.xml"))

(defun preflight-stylesheet-path ()
  "The estimate, xforms/emit/preflight.xsl."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "emit/preflight.xsl"))

(defun pager-stylesheet-path ()
  "The pager, xforms/emit/pager.xsl."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "emit/pager.xsl"))

(defun parse-text-document (text)
  (dom:parse-xml (coerce text '(simple-array character (*)))))

(defun layout-metrics (&optional (path (layout-metrics-path)))
  "The metrics document at PATH, parsed."
  (parse-text-document (uiop:read-file-string path)))

(defun estimate-layout-to-string (ir &key (target :uikit) (layout :compact) (title t) (version t)
                                       focus fit metrics reports (output :estimate))
  "IR — the compiled-form IR, a document (COMPILE-FORM) — estimated by
   emit/preflight.xsl, as text. TARGET :UIKIT, :SWIFTUI or :HTML; LAYOUT
   :COMPACT (the emitters' row styles) or :STACKED (every label above its
   value, as the emitters drew before the compact layout); TITLE and VERSION
   whether the scene shows the form's title above it and the version block
   under it (uikit, as selvedge-remote publishes); FOCUS a control's key, for
   the keyboard; FIT a list of (CLASS . ORIENTATION) the form must fit,
   strings, by default the target's own; METRICS the metrics document
   (LAYOUT-METRICS by default); REPORTS a device report overlay; OUTPUT
   :ESTIMATE the whole report or :PLAN the paging plan alone."
  (emit-with (preflight-stylesheet-path) ir
             (append (list (cons "metrics" (or metrics (layout-metrics)))
                           (cons "target" (string-downcase (symbol-name target)))
                           (cons "layout" (string-downcase (symbol-name layout)))
                           (cons "title-shown" (if title "yes" "no"))
                           (cons "version-shown" (if version "yes" "no"))
                           (cons "output" (string-downcase (symbol-name output))))
                     (and focus (list (cons "focus" focus)))
                     (and fit (list (cons "fit" (format nil "~{~a~^ ~}"
                                                        (mapcar (lambda (c) (format nil "~a:~a" (car c) (cdr c))) fit)))))
                     (and reports (list (cons "reports" reports))))))

(defun estimate-layout (ir &rest keys &key &allow-other-keys)
  "The estimate (ESTIMATE-LAYOUT-TO-STRING, KEYS) as a document:
   <layout-estimate> holding a <scene> per scene (a case of a navigation
   switch is a scene of its own), each with its <box>es and a <viewport>
   per device class and orientation, and the <plan>."
  (parse-text-document (apply #'estimate-layout-to-string ir keys)))

(defun layout-children (node name)
  "NODE's element children named NAME (NAMED-CHILDREN)."
  (named-children node name))

(defun layout-attr (node name)
  "NODE's no-namespace attribute NAME's value, or NIL (ATTR)."
  (attr node name))

(defun estimate-viewports (estimate &key class orientation scene)
  "The <viewport> elements of ESTIMATE (a document), narrowed to CLASS,
   ORIENTATION and SCENE (strings) when given."
  (loop for s in (layout-children (nav:document-element estimate) "scene")
        when (or (null scene) (equal scene (layout-attr s "id")))
          append (loop for v in (layout-children s "viewport")
                       when (and (or (null class) (equal class (layout-attr v "class")))
                                 (or (null orientation) (equal orientation (layout-attr v "orientation"))))
                         collect v)))

(defun controls-below-fold (estimate &key class orientation scene)
  "The keys of the controls ESTIMATE puts below the fold — not wholly
   visible without scrolling — in CLASS and ORIENTATION, per scene: a list
   of (SCENE CLASS ORIENTATION KEYS)."
  (loop for s in (layout-children (nav:document-element estimate) "scene")
        when (or (null scene) (equal scene (layout-attr s "id")))
          append (loop for v in (estimate-viewports estimate :class class :orientation orientation
                                                             :scene (layout-attr s "id"))
                       collect (list (layout-attr s "id") (layout-attr v "class") (layout-attr v "orientation")
                                     (mapcar (lambda (b) (layout-attr b "key")) (layout-children v "below"))))))

(defun controls-under-keyboard (ir focus &rest keys &key class orientation &allow-other-keys)
  "With the control FOCUS focused, the keys the keyboard covers, per cell: a
   list of (CLASS ORIENTATION COVERED FOCUS-COVERED-UNSCROLLED), the last
   true when the focused field is itself under the keyboard unless the
   client scrolls it into view. KEYS go to ESTIMATE-LAYOUT."
  (let ((estimate (apply #'estimate-layout ir :focus focus
                         (loop for (k v) on keys by #'cddr unless (member k '(:class :orientation)) append (list k v)))))
    (loop for v in (estimate-viewports estimate :class class :orientation orientation)
          for kb = (first (layout-children v "keyboard"))
          when kb
            collect (list (layout-attr v "class") (layout-attr v "orientation")
                          (mapcar (lambda (c) (layout-attr c "key")) (layout-children kb "covered"))
                          (equal (layout-attr kb "focus-covered-unscrolled") "true")))))

(defun estimate-overflows (estimate)
  "The cells ESTIMATE says the form must fit and does not: a list of
   (SCENE CLASS ORIENTATION OVERFLOW KEYS-BELOW), OVERFLOW in points."
  (loop for s in (layout-children (nav:document-element estimate) "scene")
        append (loop for v in (layout-children s "viewport")
                     when (and (equal (layout-attr v "fit") "true") (equal (layout-attr v "fits") "false"))
                       collect (list (layout-attr s "id") (layout-attr v "class") (layout-attr v "orientation")
                                     (read-from-string (layout-attr v "overflow"))
                                     (mapcar (lambda (b) (layout-attr b "key")) (layout-children v "below"))))))

(defun estimate-plan (estimate)
  "ESTIMATE's <plan> element."
  (first (layout-children (nav:document-element estimate) "plan")))

;;; ── The pager ─────────────────────────────────────────────────────────

(defun page-form-to-string (form plan)
  "FORM — an XForms document, parsed — with its UI cut into the steps PLAN
   (an ESTIMATE-PLAN element of more than one page) says, by emit/pager.xsl,
   as text. The model is copied unchanged."
  (let ((breaks (mapcar (lambda (p) (layout-attr p "from")) (layout-children plan "page"))))
    (emit-with (pager-stylesheet-path) form
               (list (cons "breaks" (format nil "~{~a~^ ~}" breaks))
                     (cons "depth" (layout-attr plan "depth"))))))

(defclass layout-verdict ()
  ((form :initarg :form :reader layout-verdict-form
         :documentation "The form to serve: the source, or the paged form.")
   (text :initarg :text :reader layout-verdict-text
         :documentation "The paged form's text, or NIL when it was not paged.")
   (estimate :initarg :estimate :reader layout-verdict-estimate
             :documentation "The estimate of the form as served.")
   (before :initarg :before :reader layout-verdict-before
           :documentation "The estimate of the source form, before any paging.")
   (pages :initarg :pages :reader layout-verdict-pages)
   (warnings :initarg :warnings :reader layout-verdict-warnings
             :documentation "(CODE DETAIL WHERE), the shape of the OpenUI layer's
refusals: :LAYOUT-OVERFLOW (the form will not fit a cell it must, and is
not paged: the author asked to scroll, or it declares its own steps),
:LAYOUT-TOO-TALL (one unit is taller than a step), :LAYOUT-PAGED (it was
paged, saying into how many steps and for which cells),
:LAYOUT-SCROLL-IN-STEP (a cell no step can fit, where each step scrolls: a
warning, never a refusal, since no paging can help it).")))

(defun describe-overflow (overflow)
  "One overflow (SCENE CLASS ORIENTATION POINTS KEYS) in words."
  (destructuring-bind (scene class orientation points keys) overflow
    (format nil "an estimated ~d points too tall for ~a in ~a~:[~*~; (~a)~]; below the fold: ~:[none~;~:*~{~a~^, ~}~]"
            (round points) (class-words class) orientation (not (equal scene "Form")) scene keys)))

(defun class-words (class)
  (or (cdr (assoc class '(("iphone" . "an iPhone") ("ipad-mini" . "an iPad mini") ("ipad" . "an iPad")
                          ("vision-window" . "a Vision Pro window") ("browser" . "a browser window"))
                  :test #'string=))
      class))

(defun scroll-in-step-warnings (plan overflows)
  "For each cell PLAN says paging cannot serve (its <scroll-in-step>: a step
   there would hold fewer than three units, the chrome every step carries
   plus the form's three shortest units taller than the cell's visible
   height) that OVERFLOWS (ESTIMATE-OVERFLOWS' entries, of the form as
   served) reaches, one warning (:LAYOUT-SCROLL-IN-STEP DETAIL NIL): each
   step scrolls there, and the controls below the fold. Answers (values
   WARNINGS REST), REST the overflows on other cells."
  (let* ((cells (mapcar (lambda (s) (list (layout-attr s "class") (layout-attr s "orientation")
                                          (layout-attr s "room") (layout-attr s "chrome")
                                          (layout-attr s "least") (layout-attr s "fewest")))
                        (layout-children plan "scroll-in-step")))
         (mine (lambda (o) (find-if (lambda (c) (and (equal (first c) (second o)) (equal (second c) (third o)))) cells)))
         (warnings
           (loop for c in cells
                 for hit = (remove-if-not (lambda (o) (eq (funcall mine o) c)) overflows)
                 when hit
                   collect (destructuring-bind (class orientation room chrome least fewest) c
                             (list :layout-scroll-in-step
                                   (format nil "~a in ~a has an estimated ~a points for a step, and a step of ~a units needs ~a (its chrome ~a and its ~a shortest units ~a): a step there would hold fewer, so each step scrolls there; below the fold: ~{~a~^, ~}"
                                           (class-words class) orientation room fewest
                                           (+ (read-from-string chrome) (read-from-string least)) chrome fewest least
                                           (remove-duplicates (loop for o in hit append (fifth o)) :test #'equal :from-end t))
                                   nil)))))
    (values warnings (remove-if mine overflows))))

(defun fit-form (form &rest keys &key &allow-other-keys)
  "FORM — an XForms document, parsed — made to fit TARGET's device classes:
   compiled and estimated (KEYS go to ESTIMATE-LAYOUT: :TARGET, :FIT …); when it overflows a
   cell it must fit, paged into steps (emit/pager.xsl) and estimated again,
   unless its author declared xfl:scroll or the form declares its own steps
   (a top-level switch), which are honoured and warned of. A cell paging
   cannot serve (where a step would hold fewer than three units: preflight.xsl's
   THREE UNITS A STEP, OR SCROLL) does not decide the paging; where the form
   overflows it, it is reported once as :LAYOUT-SCROLL-IN-STEP (each step
   scrolls there), not as :LAYOUT-OVERFLOW. A LAYOUT-VERDICT."
  (let* ((ir (compile-form form))
         (before (apply #'estimate-layout ir keys))
         (plan (estimate-plan before))
         (pages (parse-integer (layout-attr plan "pages")))
         (why (layout-attr plan "why"))
         (paging (member why '("overflow" "fits") :test #'equal))
         (overflows (estimate-overflows before))
         (warnings '()))
    (dolist (tall (layout-children plan "too-tall"))
      (push (list :layout-too-tall
                  (format nil "~a is an estimated ~a points tall: taller than a step, so paging cannot bring it on screen"
                          (layout-attr tall "key") (layout-attr tall "height"))
                  (layout-attr tall "key"))
            warnings))
    (if (and (> pages 1) (equal why "overflow"))
        (let* ((text (page-form-to-string form plan))
               (paged (parse-text-document text))
               (after (apply #'estimate-layout (compile-form paged) keys)))
          (push (list :layout-paged
                      (format nil "paged into ~d steps: unpaged, the form would be ~{~a~^; ~}"
                              pages (mapcar #'describe-overflow (nth-value 1 (scroll-in-step-warnings plan overflows))))
                      nil)
                warnings)
          (multiple-value-bind (scrolls rest) (scroll-in-step-warnings plan (estimate-overflows after))
            (dolist (o rest)
              (push (list :layout-overflow (format nil "a step is still ~a" (describe-overflow o)) (first o)) warnings))
            (dolist (s scrolls) (push s warnings)))
          (make-instance 'layout-verdict :form paged :text text :estimate after :before before
                                         :pages pages :warnings (nreverse warnings)))
        (multiple-value-bind (scrolls rest) (if paging (scroll-in-step-warnings plan overflows) (values '() overflows))
          (dolist (o rest)
            (push (list :layout-overflow
                        (format nil "~a (~a)" (describe-overflow o)
                                (cond ((equal why "author-scroll") "not paged: the form asks to scroll (xfl:scroll)")
                                      ((equal why "declared-steps") "not paged: the form declares its own steps")
                                      (t why)))
                        (first o))
                  warnings))
          (dolist (s scrolls) (push s warnings))
          (make-instance 'layout-verdict :form form :text nil :estimate before :before before
                                         :pages 1 :warnings (nreverse warnings))))))
