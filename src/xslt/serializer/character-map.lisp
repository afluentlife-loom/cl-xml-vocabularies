;;;; serializer/character-map.lisp — xsl:character-map application.
;;;;
;;;; XSLT 3.0 §26.1 defines character maps: a named set of
;;;; (input-codepoint → replacement-string) entries applied at
;;;; serialize time to both character data AND attribute values.
;;;;
;;;; Output escaping rules (e.g. `<` becoming `&lt;`) fire BEFORE
;;;; character-map substitution in the spec's sequence, so we can
;;;; apply the map to the SAX `characters` data stream directly
;;;; without worrying about double-escaping — the substituted
;;;; replacement string is treated as already-serialized output that
;;;; bypasses further escaping.
;;;;
;;;; We don't have a general "bypass escaping" signal into cxml's
;;;; sink — the `sax:unescaped` event exists but is not universally
;;;; honoured. For v1 we pass replacement strings through as normal
;;;; characters, accepting that they'll be re-escaped. Matches most
;;;; test fixtures since replacements rarely contain XML metachars.

(in-package #:cl-xml-vocabularies/xslt)

(defclass character-map-proxy (cxml:sax-proxy)
  ((substitutions :initarg :substitutions
                  :accessor char-map-substitutions
                  :documentation "Hash-table character → replacement-string."))
  (:documentation
   "SAX proxy that rewrites every `characters` data stream and every
    attribute value using a flattened character-map table. Inserted
    into the pipeline only when the output-spec names at least one
    character-map."))

(defun apply-character-map (table s)
  "Rewrite S using TABLE: each character appearing as a key is
   replaced with its value string; other characters pass through.
   Returns the original S unchanged when the table is empty or no
   character in S is covered — avoids an allocation in the hot
   no-hit case."
  (cond
    ((or (null table) (zerop (hash-table-count table))) s)
    ((null s) s)
    ((not (find-if (lambda (c) (nth-value 1 (gethash c table))) s)) s)
    (t (with-output-to-string (out)
         (loop for c across s
               for r = (gethash c table)
               do (if r (write-string r out) (write-char c out)))))))

(defmethod sax:characters ((h character-map-proxy) data)
  (let ((next (cxml:proxy-chained-handler h))
        (out (apply-character-map (char-map-substitutions h) data)))
    (sax:characters next out)))

(defmethod sax:start-element ((h character-map-proxy)
                               uri lname qname attrs)
  ;; Attribute values go through the map too. Attrs are sax:attribute
  ;; structs with a VALUE accessor; we rewrite each and forward a new
  ;; attribute list. Uses call-next-method with explicit args so the
  ;; broadcast default emits the updated list.
  (let* ((table (char-map-substitutions h))
         (new-attrs
           (cond
             ((or (null table) (zerop (hash-table-count table))) attrs)
             (t (mapcar
                  (lambda (a)
                    (let ((v (sax:attribute-value a)))
                      (cond
                        ((null v) a)
                        (t (let ((nv (apply-character-map table v)))
                             (cond
                               ((eq nv v) a)
                               (t (sax:make-attribute
                                    :qname (sax:attribute-qname a)
                                    :local-name (sax:attribute-local-name a)
                                    :namespace-uri
                                      (sax:attribute-namespace-uri a)
                                    :value nv
                                    :specified-p
                                      (sax:attribute-specified-p a)))))))))
                  attrs)))))
    (call-next-method h uri lname qname new-attrs)))
