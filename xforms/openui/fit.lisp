;;;; xforms/openui/fit.lisp — a translated program made to fit its devices
;;;; before it is served: the pre-flight layout estimate (the xforms system's
;;;; FIT-FORM) run over the translation, the form paged into steps when it
;;;; would not fit, and what was found reported on the channel the layer's
;;;; refusals use, (CODE DETAIL WHERE), so a host shows it where it shows a
;;;; refusal (selvedge-remote's red line, ouiRefusal).
;;;;
;;;; Opt-in: TRANSLATE-PROGRAM does not call it (a compile and two estimates
;;;; per save, and a served form that changes shape), so a host asks for it
;;;; once, after translating and before checking and serving.

(in-package #:cl-xml-vocabularies-xforms-openui)

(defparameter +layout-namespace+ "urn:cl-xml-vocabularies:xforms-layout"
  "The layout appearances' namespace (xforms/emit/form-layout.xsl): xfl:scroll
   or xfl:steps on the form's outermost group, xfl:above or xfl:beside on a
   control.")

(defun declare-scroll (text)
  "TEXT, a translation's XForms document, with the interface author's
   preference to scroll declared on its outermost group: appearance
   xfl:scroll, a declared effect the compiler carries (hints.xsl) and the
   estimate honours. TEXT unchanged when the body has no group or its first
   group already declares an appearance."
  (let* ((body (search "<h:body>" text))
         (group (and body (search "<xf:group " text :start2 body)))
         (end (and group (position #\> text :start group))))
    (if (and end (not (search "appearance=" text :start2 group :end2 end)))
        (concatenate 'string (subseq text 0 (+ group 10))
                     (format nil "xmlns:xfl=\"~a\" appearance=\"xfl:scroll\" " +layout-namespace+)
                     (subseq text (+ group 10)))
        text)))

(defun fit-translation (translation &key (target :uikit) fit prefer (on-overflow :warn) metrics reports)
  "TRANSLATION (TRANSLATE-PROGRAM's, not refused) made to fit TARGET's device
   classes (FIT: a list of (CLASS . ORIENTATION), else the target's own):
   when it would not fit, its document, text and host lowering replaced by
   the form paged into steps (xforms/emit/pager.xsl: one switch, the model
   unchanged). PREFER :SCROLL is the interface author's preference to keep
   one scrolling page (declared on the form as xfl:scroll), honoured: not
   paged, and warned of. What was found goes to TRANSLATION-LAYOUT-WARNINGS
   as (CODE DETAIL WHERE): :LAYOUT-PAGED, :LAYOUT-OVERFLOW (still will not
   fit: the device class and the controls below the fold),
   :LAYOUT-TOO-TALL, :LAYOUT-SCROLL-IN-STEP (a device class no step can fit,
   an iPhone held sideways: each step scrolls there; never refused, since no
   paging can help it). ON-OVERFLOW :REFUSE makes an overflow or a unit too
   tall a refusal too (TRANSLATION-REFUSALS, the document NIL), so a host
   that shows refusals shows it without a change. METRICS and REPORTS go to
   the estimate (a device's report replaces the table's values). Returns
   TRANSLATION."
  (when (translation-document translation)
    (let* ((text (if (eq prefer :scroll) (declare-scroll (translation-text translation)) (translation-text translation)))
           (verdict (xf:fit-form (parse-text text) :target target :fit fit :metrics metrics :reports reports))
           (warnings (xf:layout-verdict-warnings verdict))
           (paged (xf:layout-verdict-text verdict))
           (final (or paged text)))
      (setf (translation-layout-warnings translation) warnings)
      (unless (string= final (translation-text translation))
        (setf (translation-text translation) final
              (translation-document translation) (parse-text final)
              (translation-host-text translation) (host-text final)
              (translation-host-document translation) (parse-text (translation-host-text translation))))
      (when (eq on-overflow :refuse)
        (let ((bad (remove-if-not (lambda (w) (member (first w) '(:layout-overflow :layout-too-tall))) warnings)))
          (when bad
            (setf (translation-refusals translation) (append (translation-refusals translation) bad)
                  (translation-document translation) nil)))))
    translation))
