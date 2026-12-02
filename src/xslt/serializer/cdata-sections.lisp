;;;; serializer/cdata-sections.lisp — cdata-section-elements.
;;;;
;;;; xsl:output/@cdata-section-elements names a list of element QNames
;;;; whose text-node children must be serialized as `<![CDATA[…]]>`
;;;; sections rather than as escaped character data (§20 of XSLT 2.0).
;;;;
;;;; Implementation: track the element stack; when inside a listed
;;;; element, wrap each characters() event in start-cdata / end-cdata.
;;;; cxml's sink honours those boundary events and emits the CDATA
;;;; delimiter itself, so we don't duplicate escaping logic here.
;;;;
;;;; One subtle rule: embedded `]]>` in the data would break the
;;;; CDATA section. Per spec we split the data at each `]]>` and emit
;;;; as multiple adjacent CDATA sections — `]]]]><![CDATA[>`. We
;;;; handle it inside this proxy rather than relying on the sink.

(in-package #:cl-xml-vocabularies/xslt)

(defclass cdata-sections-proxy (cxml:sax-proxy)
  ((active-names :initarg :names :accessor cdata-sections-names
                 :documentation
                 "List of element local-names whose characters should be
                  wrapped in CDATA. Compared case-sensitively against
                  each start-element's lname.")
   (depth-stack :initform nil :accessor cdata-sections-depth-stack
                :documentation
                "Stack of booleans, one per open element: T iff that
                 element's content should go out as CDATA."))
  (:documentation
   "SAX proxy that converts character-data inside listed elements
    into CDATA sections. Applies when xsl:output lists names under
    `cdata-section-elements`."))

(defun element-requires-cdata-p (uri lname names)
  "T iff the element URI / LNAME is one of the cdata-section-element
   names — EXPANDED names, (uri . local), as the output definition holds
   them since 2026-09-28."
  (and names (member (cons (or uri "") lname) names :test #'equal) t))

(defmethod sax:start-element ((h cdata-sections-proxy)
                               uri lname qname attrs)
  (declare (ignore qname attrs))
  (push (element-requires-cdata-p uri lname (cdata-sections-names h))
        (cdata-sections-depth-stack h))
  (call-next-method))

(defmethod sax:end-element ((h cdata-sections-proxy) uri lname qname)
  (declare (ignore uri lname qname))
  (pop (cdata-sections-depth-stack h))
  (call-next-method))

(defmethod sax:characters ((h cdata-sections-proxy) data)
  (cond
    ((first (cdata-sections-depth-stack h))
      (emit-cdata-safely (cxml:proxy-chained-handler h) data))
    (t (call-next-method))))

(defun emit-cdata-safely (sink data)
  "Emit DATA as one or more CDATA sections, splitting at any `]]>`
   occurrence so the delimiter never appears inside a CDATA span.

   THE MARKUP IS WRITTEN HERE, not requested from the sink, and the
   difference is visible in the output. Bracketing each chunk with
   start-cdata / end-cdata and letting cxml write the delimiters looks
   equivalent and is not: cxml's SAX:CHARACTERS emits a CDATA section
   only when the data contains no `]]` at all —

       ((and (eq (car (stack sink)) :cdata) … (not (search #\"]]\" data)))

   — and falls back to escaped text otherwise. The FIRST chunk of a
   split always ends in `]]`, by construction, so that guard rejected
   exactly the chunk the split had just made safe, and the output was

       <d>a]]<![CDATA[>b]]></d>

   with the leading run left bare. The characters are right and the
   spelling is not Saxon's, which is why it read as cosmetic for as
   long as nothing compared it.

   The guard is over-conservative rather than wrong: `<![CDATA[a]]]]>`
   is well-formed and yields `a]]`, because a parser scans for the
   FIRST `]]>` and in `a]]]]>` that starts at index 3. cxml's own
   source carries a note about splitting into multiple sections as
   unfinished business. We already do the splitting, so we write the
   delimiters too.

   Fixed 2026-08-18; the last of the four defects the Tier 2 parity
   cases turned up."
  (labels ((emit-chunk (s)
             (sax:unescaped sink (concatenate 'string "<![CDATA[" s "]]>"))))
    (let ((pos 0)
          (len (length data)))
      (loop
        (let ((idx (search "]]>" data :start2 pos)))
          (cond
            ((null idx)
             (when (< pos len)
               (emit-chunk (subseq data pos)))
             (return))
            (t
             ;; Emit up to and including `]]`, then start a new CDATA
             ;; containing the `>` — splitting the close sequence.
             (emit-chunk (subseq data pos (+ idx 2)))
             (setf pos (+ idx 2)))))))))
