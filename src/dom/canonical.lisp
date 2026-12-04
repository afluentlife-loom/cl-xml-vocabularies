;;;; canonical.lisp — Canonical XML 1.0 over OUR OWN event protocol.
;;;;
;;;; WHY A SECOND IMPLEMENTATION. PIECE-TO-C14N-OCTETS (piece-xml.lisp)
;;;; canonicalises by walking a piece document. It was then used to
;;;; judge whether the tree and piece result builders agree — but BOTH
;;;; sides of that comparison went through it, so it proved the two
;;;; documents equal UNDER OUR OWN NORMALISATION. A bug there that
;;;; erased a real difference would have been invisible.
;;;;
;;;; This is the other path: event-driven rather than tree-driven,
;;;; string-based rather than slice-based, so the two share no code and
;;;; fail differently. Not fully independent — same author, same
;;;; possible misreading of the spec — but that is most of the value of
;;;; a differential, and it is what the piece pipeline's correctness
;;;; question actually needs.
;;;;
;;;; THE PROTOCOL IS OURS, DELIBERATELY. It would have been shorter to
;;;; write this against `sax:`, and that is exactly what
;;;; backlog_dependency_free_core says not to do: the canonicalisation
;;;; is substrate-neutral and only the ADAPTER should know what a
;;;; cxml-stp document is. Adding a producer means adding an adapter,
;;;; not touching this.
;;;;
;;;; WHAT IT CANNOT DO, and the piece version cannot either — which is
;;;; what makes them comparable: no DTD default attributes (an event
;;;; stream cannot invent nodes the producer did not report), and no
;;;; document-subset canonicalisation. Neither is sufficient for XML
;;;; Signature's `Reference URI="#id"` case.

(in-package #:cl-xml-vocabularies/dom)

;;; The event protocol itself — the seven generics and their permissive
;;; defaults — moved to navigator.lisp on 2026-08-19, so that it is
;;; declared BEFORE its producers rather than beside its first consumer.
;;; SCAFFOLD.LISP loads before this file and is now a producer (see
;;; SCAFFOLD-EMIT-EVENTS), which a protocol defined here could not have
;;; served without a forward reference. The c14n handler below is an
;;; IMPLEMENTATION of that protocol and stays here; the split mirrors
;;; sink.lisp, where the sink protocol likewise sits apart from the
;;; sinks that implement it.

;;; ------------------------------------------------------------------
;;; The canonicaliser

(defstruct (c14n-handler (:conc-name c14n-))
  (out (make-array 4096 :element-type '(unsigned-byte 8)
                        :adjustable t :fill-pointer 0))
  ;; Bindings already RENDERED by this element or an ancestor. `xml` is
  ;; pre-bound: XML binds it permanently and it must never be declared.
  (scope (list (cons "xml" "http://www.w3.org/XML/1998/namespace")))
  (stack '() :type list)
  (with-comments nil)
  ;; A tally of what was EMITTED, for parity against the source.
  ;;
  ;; A checksum cannot catch a canonicaliser that drops or invents
  ;; attributes: the output stays well-formed and plausible, and two
  ;; implementations with the SAME omission agree with each other.
  ;; Counting is the cheap independent check — it compares the sink
  ;; against the document rather than against another sink.
  ;;
  ;; NAMESPACES is counted separately and deliberately: a declaration
  ;; is not an attribute in either substrate's model, and C14N drops
  ;; superfluous ones by design, so that count is expected to differ
  ;; from the source's and only the ATTRIBUTE count is a parity
  ;; invariant.
  (elements 0 :type fixnum)
  (attributes 0 :type fixnum)
  (namespaces 0 :type fixnum)
  (texts 0 :type fixnum)
  (comments 0 :type fixnum)
  (pis 0 :type fixnum))

(defun c14n-census (handler)
  "What the sink emitted."
  (list :elements (c14n-elements handler)
        :attributes (c14n-attributes handler)
        :namespaces (c14n-namespaces handler)
        :texts (c14n-texts handler)
        :comments (c14n-comments handler)
        :pis (c14n-pis handler)))

(defun node-census (node &key (count-text t))
  "The same tally taken from a SOURCE document, through the navigator
   generics — so it works on a scaffold, a piece document, STP or
   s-xml alike, and can be compared against C14N-CENSUS.

   COUNT-TEXT is off when comparing against a canonicaliser that has
   coalesced adjacent text, which C14N does not do but a serialiser
   might."
  (let ((elements 0) (attributes 0) (texts 0) (comments 0) (pis 0))
    (labels ((walk (n)
               (case (node-type n)
                 (:element (incf elements)
                           (incf attributes (length (attributes n)))
                           (mapc #'walk (child-nodes n)))
                 (:text (when count-text (incf texts)))
                 (:comment (incf comments))
                 (:processing-instruction (incf pis))
                 (t (mapc #'walk (child-nodes n))))))
      (walk node))
    (list :elements elements :attributes attributes
          :texts texts :comments comments :pis pis)))

(defun census-parity (node handler &key (keys '(:elements :attributes :pis)))
  "Do the source document and what the sink emitted agree?

   Returns (values OK-P source sink mismatched-keys). :NAMESPACES is
   NOT compared — see the struct comment. :COMMENTS is not in the
   default keys either, because the without-comments variant of C14N
   drops them on purpose."
  (let* ((source (node-census node))
         (sink (c14n-census handler))
         (bad (remove-if (lambda (k) (eql (getf source k) (getf sink k))) keys)))
    (values (null bad) source sink bad)))

(defun %c14n-put (h string)
  "Append STRING as UTF-8."
  (let ((out (c14n-out h)))
    (loop for b across (sb-ext:string-to-octets string :external-format :utf-8)
          do (vector-push-extend b out))))

(defun %c14n-escape (h string attributep)
  "Canonical XML 1.0 escaping — NOT the ordinary table.

   Text: `&` `<` `>` and CR as `&#xD;`. Attribute values: `&` `<` `\"`
   and tab / LF / CR as HEX character references. `>` is left alone in
   an attribute value and `'` is never escaped anywhere."
  (loop for c across string
        do (case c
             (#\& (%c14n-put h "&amp;"))
             (#\< (%c14n-put h "&lt;"))
             (#\> (if attributep (%c14n-put h ">") (%c14n-put h "&gt;")))
             (#\" (if attributep (%c14n-put h "&quot;") (%c14n-put h "\"")))
             (#\Tab (if attributep (%c14n-put h "&#x9;") (%c14n-put h (string c))))
             (#\Newline (if attributep (%c14n-put h "&#xA;") (%c14n-put h (string c))))
             (#\Return (%c14n-put h "&#xD;"))
             (t (%c14n-put h (string c))))))

(defun %c14n-qname (prefix local)
  (if (plusp (length prefix)) (concatenate 'string prefix ":" local) local))

(defun %c14n-with-undeclaration (prefix uri namespaces scope needed)
  "NEEDED, with (\"\" . \"\") added when Canonical XML 1.1 §2.3 asks for
   `xmlns=\"\" if and only if ... The nearest ancestor element of E in the
   node-set has a default namespace node in the node-set': E's default is
   empty — its own unprefixed name has no namespace, or it undeclares the
   default among NAMESPACES — and the default SCOPE rendered above it is
   not. Its own function so XML-START-ELEMENT stays under the CC ratchet's
   ceiling (X40a-5, 2026-10-16)."
  (let ((empty-here (or (and (zerop (length prefix)) (zerop (length uri)))
                        (find-if (lambda (n) (and (zerop (length (or (car n) "")))
                                                  (zerop (length (or (cdr n) "")))))
                                 namespaces)))
        (above (or (cdr (assoc "" scope :test #'string=)) "")))
    (if (and empty-here (plusp (length above)))
        (cons (cons "" "") needed)
        needed)))

(defmethod xml-start-element ((h c14n-handler) prefix local uri namespaces attributes
                              &optional symbol)
  ;; SYMBOL ignored: canonical XML is defined on the EXPANDED NAME as
  ;; text, and this handler's whole job is to write bytes. The identity
  ;; is for consumers that MATCH names rather than serialise them.
  (declare (ignore symbol))
  (let* ((prefix (or prefix "")) (uri (or uri ""))
         (scope (c14n-scope h))
         (needed '()))
    (flet ((want (p u)
             (when (and (plusp (length u))
                        (not (let ((hit (assoc p scope :test #'string=)))
                               (and hit (string= (cdr hit) u))))
                        (not (assoc p needed :test #'string=)))
               (push (cons p u) needed))))
      (want prefix uri)
      (dolist (n namespaces) (want (or (car n) "") (or (cdr n) "")))
      (dolist (a attributes)
        (when (plusp (length (or (first a) "")))
          (want (first a) (or (third a) ""))))
      (setf needed (%c14n-with-undeclaration prefix uri namespaces scope needed)))
    ;; Declarations first, sorted by prefix (the default namespace, with
    ;; the empty prefix, sorts least) — then attributes by (uri, local).
    (setf needed (sort needed #'string< :key #'car))
    (incf (c14n-elements h))
    (incf (c14n-namespaces h) (length needed))
    (incf (c14n-attributes h) (length attributes))
    (%c14n-put h "<")
    (%c14n-put h (%c14n-qname prefix local))
    (dolist (n needed)
      (%c14n-put h (if (plusp (length (car n)))
                       (concatenate 'string " xmlns:" (car n) "=\"")
                       " xmlns=\""))
      (%c14n-escape h (cdr n) t)
      (%c14n-put h "\""))
    (dolist (a (sort (copy-list attributes)
                     (lambda (x y)
                       (let ((ux (or (third x) "")) (uy (or (third y) "")))
                         (or (string< ux uy)
                             (and (string= ux uy) (string< (second x) (second y))))))))
      (%c14n-put h " ")
      (%c14n-put h (%c14n-qname (or (first a) "") (second a)))
      (%c14n-put h "=\"")
      (%c14n-escape h (or (fourth a) "") t)
      (%c14n-put h "\""))
    (%c14n-put h ">")
    (push scope (c14n-stack h))
    (setf (c14n-scope h) (append needed scope))))

(defmethod xml-end-element ((h c14n-handler) prefix local uri &optional symbol)
  (declare (ignore symbol))
  (declare (ignore uri))
  ;; C14N 1.0 has no empty-element syntax: every element gets both tags.
  (%c14n-put h "</")
  (%c14n-put h (%c14n-qname (or prefix "") local))
  (%c14n-put h ">")
  (setf (c14n-scope h) (pop (c14n-stack h))))

(defmethod xml-text ((h c14n-handler) string)
  (incf (c14n-texts h))
  (%c14n-escape h string nil))

(defun %c14n-root-child (h write)
  "Call WRITE, which writes a PI or a comment, with
   Canonical XML 1.1 §2.3's white space for a child of the root node: `a trailing #xA is
   rendered after the closing PI symbol for PI children of the root node
   with a lesser document order than the document element, and a leading
   #xA is rendered before the opening PI symbol of PI children of the root
   node with a greater document order than the document element' (and the
   same for comments). A child of the root node is one with no element
   open; it follows the document element when one has been started
   (X40a-5, 2026-10-16)."
  (let ((root-child (null (c14n-stack h)))
        (after (plusp (c14n-elements h))))
    (when (and root-child after) (%c14n-put h (string #\Newline)))
    (funcall write)
    (when (and root-child (not after)) (%c14n-put h (string #\Newline)))))

(defmethod xml-comment ((h c14n-handler) string)
  (incf (c14n-comments h))
  (when (c14n-with-comments h)
    (%c14n-root-child h (lambda () (%c14n-put h "<!--") (%c14n-put h string) (%c14n-put h "-->")))))

(defmethod xml-processing-instruction ((h c14n-handler) target data)
  (incf (c14n-pis h))
  (%c14n-root-child h (lambda ()
                        (%c14n-put h "<?")
                        (%c14n-put h target)
                        (when (plusp (length data)) (%c14n-put h " ") (%c14n-put h data))
                        (%c14n-put h "?>"))))

(defun c14n-result (h)
  (coerce (c14n-out h) '(simple-array (unsigned-byte 8) (*))))

;;; ------------------------------------------------------------------
;;; The cxml-stp ADAPTER — the only part that knows what STP is.

(defun piece-emit-events (node handler)
  "Drive HANDLER from a piece document — the second producer, and the
   one that makes the differential compare IMPLEMENTATIONS rather than
   REPRESENTATIONS.

   Driving the event canonicaliser from STP and the tree-driven one
   from pieces compared two different documents, because the two
   substrates do not carry the same information. `copy-49.xml` in the
   W3C corpus is the case that showed it: its root declares
   `xmlns=\"some1\"` and is itself PREFIXED, so the default namespace
   is in scope but unused there. cxml's STP builder does not keep that
   declaration — `find-namespace \"\"` on the root answers `\"\"` and
   the binding is absent from the extra namespaces — because STP
   resolves each unprefixed descendant to `some1` on its own and has
   no need of the root's copy. The scaffold keeps it. So the two
   canonicalisers disagreed while both were right about the tree they
   were given.

   With this, both start from the same piece document and any
   disagreement is a canonicaliser bug, which is what the guard is
   for."
  (let ((pd (pn-document node)))
    (labels ((emit (n)
               (let ((i (pn-index n)))
                 (case (node-type n)
                   (:document
                    (xml-start-document handler)
                    (mapc #'emit (child-nodes n))
                    (xml-end-document handler))
                   (:element
                    (multiple-value-bind (prefix local uri) (%qname-parts pd i)
                      (xml-start-element
                       handler prefix local uri
                       (append
                        ;; a default the tree withholds no declaration says
                        (when (%tree-default-withheld-p pd i) (list (cons "" "")))
                        (mapcar (lambda (b) (cons (or (car b) "") (or (cdr b) "")))
                                (gethash i (pd-ns-declarations pd))))
                       (mapcar (lambda (a)
                                 (multiple-value-bind (ap al au)
                                     (%attribute-parts pd a)
                                   (list ap al au (string-value a))))
                               (attributes n)))
                      (mapc #'emit (child-nodes n))
                      (xml-end-element handler prefix local uri)))
                   (:text (xml-text handler (string-value n)))
                   (:comment (xml-comment handler (string-value n)))
                   (:processing-instruction
                    (xml-processing-instruction handler (or (local-name n) "")
                                                (string-value n)))
                   (t nil)))))
      (emit node))))

(defun piece-to-c14n-via-events (node &key with-comments)
  "The event-driven canonicaliser applied to a PIECE document — the
   counterpart of PIECE-TO-C14N-OCTETS, sharing no code with it."
  (let ((h (make-c14n-handler :with-comments with-comments)))
    (piece-emit-events node h)
    (c14n-result h)))

