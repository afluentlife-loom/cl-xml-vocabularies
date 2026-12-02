;;;; tools/source-blit-guard.lisp — the copy that is a memcpy.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What is being guarded
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; NODE-SOURCE-CONTENT-RANGE lets a consumer that is writing XML
;;;; octets copy an element's children straight out of the buffer the
;;;; document was parsed from, instead of re-deriving them event by
;;;; event. The octet sink does exactly that (%SINK-COPY), and on a
;;;; 3.3 MB identity transform it is the difference between 116 ms and
;;;; 35 ms.
;;;;
;;;; It buys that by giving up BYTE equality with the tree serialiser.
;;;; A blitted range is faithful to the SOURCE where the tree path
;;;; normalises:
;;;;
;;;;   source          tree serialiser      blit
;;;;   &#65;           A                    &#65;
;;;;   <![CDATA[<z>]]> &lt;z&gt;            <![CDATA[<z>]]>
;;;;   attr='v'        attr="v"             attr='v'
;;;;   two xmlns in source order            source order
;;;;
;;;; Every row reparses to the same XDM. So the property to guard is
;;;; not "the bytes match" — it is "the INFOSETS match", and the way to
;;;; test that with what is already here is to reparse both outputs and
;;;; serialise them through the same tree serialiser.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The assertion that matters most
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; BLITS-FIRED. This guard's first version passed while the blit was
;;;; switched off: the fast path in EXEC-COPY was gated on the sink's
;;;; TYPE, and the differential harness wraps both sinks in a TEE,
;;;; which is neither type. Every case agreed, byte for byte, because
;;;; the feature under test never ran. A differential that cannot tell
;;;; "identical" from "absent" is not a differential — so each case
;;;; below declares whether it must blit, and a case that must and does
;;;; not is a FAILURE, not a pass.
;;;;
;;;; (The type test became SINK-PREFERS-COPY-P, a generic the tee
;;;; answers by asking its members. That is the fix; this is the check
;;;; that it stays fixed.)

(defpackage :source-blit-guard
  (:use :cl)
  (:local-nicknames (:nav :cl-xml-vocabularies/dom)
                    (:xslt :cl-xml-vocabularies/xslt))
  (:export #:run))
(in-package :source-blit-guard)

(defvar *failures* '())
(defvar *blits* 0)

(defun fail (label fmt &rest args)
  (push (list label (apply #'format nil fmt args)) *failures*))

(defparameter *identity-stylesheet*
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>
     <xsl:template match='@*|node()'><xsl:copy>
       <xsl:apply-templates select='@*|node()'/></xsl:copy></xsl:template>
   </xsl:stylesheet>")

;;; ───────────────────────────────────────────────────────────────────
;;; Part 1 — the range itself, against hand-computed answers.
;;;
;;; These are unit assertions on the arithmetic: the extent of a
;;; subtree is derived from the columns plus a bounded scan, and every
;;; case here is one branch of that derivation. `NIL` is a legitimate
;;; answer and several cases require it — a conservative refusal is
;;; correct, a wrong range is not.

(defparameter *range-cases*
  '(("<a>x</a>"                      "x")
    ("<a><b/></a>"                   "<b/>")
    ("<a><b><c/></b></a>"            "<b><c/></b>")
    ("<a k='&gt;'><b/></a>"          "<b/>")        ; `>` inside an attribute value
    ("<a>x<!--c--></a>"              "x<!--c-->")
    ("<a>x<?pi d?></a>"              "x<?pi d?>")
    ("<a>  <b>deep<c/></b>  </a>"    "  <b>deep<c/></b>  ")
    ("<a><b/>   </a>"                "<b/>   ")
    ("<a><b/></a  >"                 "<b/>")        ; whitespace in the end tag
    ("<a/>"                          nil)           ; no children, nothing to blit
    ("<a></a>"                       nil)
    ("<a>a &gt; b</a>"               nil)           ; last descendant decoded
    ("<a><![CDATA[<z>]]></a>"        nil)
    ("<a>x<b/>&#65;</a>"             nil)))

(defun check-ranges ()
  (let ((checks 0))
    (dolist (case *range-cases* checks)
      (destructuring-bind (xml expected) case
        (incf checks)
        (handler-case
            (let ((element (nav:document-element (nav:parse-xml xml))))
              (multiple-value-bind (octets start end)
                  (nav:node-source-content-range element)
                (let ((actual (and octets
                                   (sb-ext:octets-to-string
                                    (subseq octets start end)
                                    :external-format :utf-8))))
                  (unless (equal actual expected)
                    (fail xml "range was ~s, expected ~s" actual expected)))))
          (error (e) (fail xml "signalled ~a: ~a" (type-of e) e)))))))

;;; ───────────────────────────────────────────────────────────────────
;;; Part 2 — the differential: octet sink vs piece builder, one tee,
;;; compared by INFOSET.

(defun reserialise (string)
  "STRING parsed and written back out through the tree serialiser — the
   normal form in which every legal serialisation choice collapses onto
   one. NIL if it will not parse, which is itself a finding."
  (handler-case
      (let ((builder (nav:make-piece-builder)))
        (nav:pb-append-copy builder (nav:parse-xml string) :copy-namespaces t)
        (nav:piece-to-xml-string (nav:piece-builder-root builder)))
    (error () nil)))

(defparameter *differential-cases*
  ;; (xml . must-blit-p)
  '(("<r><a>plain</a><b/></r>"                              . t)
    ("<r><a>&#65;&#66;</a><b/></r>"                         . t)
    ("<r><a><![CDATA[<z>&amp;]]></a><b/></r>"               . t)
    ("<r><a>plain</a><b attr='&quot;q&quot;'/></r>"         . t)
    ("<r xmlns='u:1'><a xmlns:p='u:2'><p:c/></a></r>"       . t)
    ("<r xmlns:z='u:3'><a z:k='v'><b/>tail</a></r>"         . t)
    ("<r><a>x</a><!--c--><?pi d?><b>y</b></r>"              . t)
    ("<r><a>x &amp; y</a></r>"                              . nil)  ; decoded tail: refuses
    ;; `<a/>` is not blittable ITSELF (no children) but IS the whole of
    ;; `<r>`'s content, so copying `<r>` blits it. Written the other way
    ;; round first, and this guard is what said so.
    ("<r><a/></r>"                                          . t)))

(defun run-both (compiled xml)
  "Transform XML into an octet sink and a piece builder at once, so the
   two record the SAME event stream. Returns (values octet-string
   tree-string blits)."
  (let* ((source (nav:parse-xml xml))
         (octet (nav:make-octet-sink :method :xml))
         (pieces (nav:make-piece-builder))
         (before *blits*))
    (xslt:transform-prepared compiled source
                            :result-sink (nav:make-tee-sink octet pieces)
                            :finish :raw)
    (values (nav:octet-sink-string octet)
            (nav:piece-to-xml-string (nav:piece-builder-root pieces))
            (- *blits* before))))

(defun check-differential ()
  (let ((checks 0)
        (compiled (xslt:compile-stylesheet (nav:parse-xml *identity-stylesheet*))))
    (dolist (case *differential-cases* checks)
      (destructuring-bind (xml . must-blit) case
        (incf checks 2)
        (handler-case
            (multiple-value-bind (octet tree blits) (run-both compiled xml)
              ;; (a) the feature actually ran — see the header
              (cond ((and must-blit (zerop blits))
                     (fail xml "no blit fired; the case cannot be testing the blit"))
                    ((and (not must-blit) (plusp blits))
                     (fail xml "blit fired where the range should have been refused")))
              ;; (b) same infoset, whatever the bytes
              (let ((a (reserialise octet)) (b (reserialise tree)))
                (cond ((null a) (fail xml "octet output does not reparse: ~s" octet))
                      ((null b) (fail xml "tree output does not reparse: ~s" tree))
                      ((not (string= a b))
                       (fail xml "infosets differ~%      octet ~s~%      tree  ~s" octet tree)))))
          (error (e) (fail xml "signalled ~a: ~a" (type-of e) e)))))))

;;; ───────────────────────────────────────────────────────────────────

(defun run ()
  (let ((*failures* '()) (*blits* 0))
    ;; Count blits by wrapping the primitive — the guard has to observe
    ;; the feature, not just its output.
    (let ((original (symbol-function 'nav::%o-blit)))
      (unwind-protect
           (progn
             (setf (symbol-function 'nav::%o-blit)
                   (lambda (sink octets start end)
                     (when (< start end) (incf *blits*))
                     (funcall original sink octets start end)))
             (let ((checks (+ (check-ranges) (check-differential)))
                   (failed (length *failures*)))
               (when *failures*
                 (format t "~&  source-blit-guard failures:~%")
                 (dolist (f (reverse *failures*))
                   (format t "    [~a] ~a~%" (first f) (second f))))
               (values (max 0 (- checks failed)) failed)))
        (setf (symbol-function 'nav::%o-blit) original)))))
