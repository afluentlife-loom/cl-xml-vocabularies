;;;; serializer/html-raw-text.lisp — script and style are not escaped.
;;;;
;;;; §7.2 of the Serialization spec: the html output method must NOT
;;;; escape the content of `script` and `style`. A browser reads those
;;;; two elements as raw text — `&lt;` inside a script is the four
;;;; characters, not a `<` — so escaping there does not merely look
;;;; wrong in the source, it ships JavaScript and CSS that do not run:
;;;;
;;;;     wanted   <script>if (a && b) x();</script>
;;;;     was      <script>if (a &amp;&amp; b) x();</script>
;;;;
;;;; HTML ONLY. The xhtml method serialises as XML and escapes these
;;;; normally. That was confirmed against SaxonC-HE before this proxy
;;;; was written rather than reasoned from the spec, because getting
;;;; the direction backwards would corrupt every XHTML script instead
;;;; of fixing anything — and the two methods are one keyword apart.
;;;;
;;;; CONTENT, NOT ELEMENT. `<script src="a.js?x=1&y=2">` still escapes
;;;; its attribute value; it is the character data between the tags
;;;; that goes out raw. The parity case says so explicitly.
;;;;
;;;; Implementation: a depth counter rather than a boolean, so nested
;;;; elements inside a script (ill-formed HTML, but reachable through
;;;; XSLT, which will happily build one) cannot close the raw region
;;;; early.
;;;;
;;;; NOT HANDLED, and unrepresentable rather than unimplemented: script
;;;; content containing the literal `</script>`. There is no escape for
;;;; it in HTML — the spec makes emitting it an error — and neither
;;;; engine signals one today.

(in-package #:cl-xml-vocabularies/xslt)

(defparameter *html-raw-text-elements* '("script" "style")
  "Elements whose character data the html method emits unescaped.")

(defclass html-raw-text-proxy (cxml:sax-proxy)
  ((depth :initform 0 :accessor html-raw-text-depth
          :documentation
          "Nesting depth INSIDE a script/style, counting from the
           outermost one. Zero means escape normally."))
  (:documentation
   "SAX proxy that passes script/style character data through as
    SAX:UNESCAPED. Inserted for method=html only."))

(defun html-raw-text-element-p (lname)
  (and lname (member (string-downcase lname) *html-raw-text-elements*
                     :test #'equal)))

(defmethod sax:start-element ((h html-raw-text-proxy) uri lname qname attrs)
  (declare (ignore uri qname attrs))
  (when (or (plusp (html-raw-text-depth h))
            (html-raw-text-element-p lname))
    (incf (html-raw-text-depth h)))
  (call-next-method))

(defmethod sax:end-element ((h html-raw-text-proxy) uri lname qname)
  (declare (ignore uri lname qname))
  (when (plusp (html-raw-text-depth h))
    (decf (html-raw-text-depth h)))
  (call-next-method))

(defmethod sax:characters ((h html-raw-text-proxy) data)
  (if (plusp (html-raw-text-depth h))
      (sax:unescaped (cxml:proxy-chained-handler h) data)
      (call-next-method)))
