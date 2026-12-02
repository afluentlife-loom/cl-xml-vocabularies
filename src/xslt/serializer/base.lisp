;;;; serializer/base.lisp — SAX-proxy pipeline for XSLT serialization.
;;;;
;;;; XSLT 2.0's serialization spec (a separate W3C rec) defines four
;;;; output methods — xml, xhtml, html, text — each with its own rules
;;;; for character escaping, empty-element syntax, DOCTYPE placement,
;;;; CDATA sections, URI attribute encoding, and so on.
;;;;
;;;; Rather than one monolithic sink per method, we compose behaviour
;;;; from fxml:sax-proxy subclasses and chain them between STP's
;;;; serializer (upstream) and fxml's character-stream-sink (terminal).
;;;; Each rule is one proxy; each proxy is testable in isolation;
;;;; method dispatch is "which proxies are in the chain."
;;;;
;;;; Chain layout (upstream → downstream):
;;;;
;;;;   stp:serialize
;;;;     ↓ SAX events
;;;;   [character-map proxy]       -- not yet
;;;;   [cdata-sections proxy]      -- not yet
;;;;   [doctype proxy]             -- phase 2
;;;;   [empty-element proxy]       -- phase 1
;;;;   [xhtml-namespace proxy]     -- phase 3
;;;;   [html-meta-injector proxy]  -- phase 4
;;;;   [escape-uri-attrs proxy]    -- phase 4
;;;;     ↓
;;;;   fxml:make-character-stream-sink
;;;;     ↓ UTF-8 string
;;;;
;;;; Only the proxies needed for the current output-spec are inserted;
;;;; xml method with no special options chains NO proxies and writes
;;;; directly to the terminal sink (same cost as before).

(in-package #:cl-xml-vocabularies/xslt)

(defparameter *html-void-elements*
  '("area" "base" "br" "col" "embed" "hr" "img" "input" "keygen" "link"
    "meta" "param" "source" "track" "wbr")
  "HTML5 void elements (the <br>/<img> class) — never serialised as
   `<tag></tag>` even in XHTML. Serialization 3.1 §6: `The void elements
   of HTML5 are area, base, br, col, embed, hr, img, input, keygen, link,
   meta, param, source, track and wbr.' (keygen missing until 2026-10-09,
   QT3 Serialization-xhtml-2.) The canonical list travels with the
   empty-element policy but lives here since other proxies (html
   serializer, meta-injector) also need to consult it.")

(defun html-void-element-p (local-name)
  "T iff LOCAL-NAME is a void element by HTML5 rules. Case-insensitive."
  (and local-name
       (member (string-downcase local-name) *html-void-elements*
               :test #'equal)))

;;; ===================================================================
;;; Pipeline builder
;;; ===================================================================

;;; ------------------------------------------------------------------
;;; The XML declaration
;;;
;;; cxml's sink writes a FIXED declaration — its SAX:START-DOCUMENT is
;;; literally `<?xml version="1.0" encoding="` + the sink encoding +
;;; `"?>`. There is no standalone and no version: not a configuration
;;; we failed to find, but a thing the sink cannot say. So
;;; `standalone="yes"` was parsed out of xsl:output, stored in the
;;; spec, carried to the serialiser and then silently dropped, which is
;;; the worst shape a gap can take — every layer looks like it works.
;;;
;;; NARROW ON PURPOSE. We take the declaration over only when the spec
;;; asks for something cxml cannot express. In the ordinary case cxml
;;; still writes it and the bytes are untouched, because the point is
;;; to fix `standalone`, not to re-do a declaration that has been
;;; correct for months. The one-line difference between "we always
;;; write it" and "we write it when we must" is the difference between
;;; a fix and a rewrite with a fix in it.

(defun own-declaration-p (spec)
  "Does SPEC need a declaration cxml cannot produce?"
  (and (not (xslt-output-spec-omit-xml-declaration spec))
       (not (eq (xslt-output-spec-method spec) :html))
       (or (xslt-output-spec-standalone spec)
           (let ((v (xslt-output-spec-version spec)))
             (and v (not (equal v "1.0")))))
       t))

(defun write-xml-declaration (stream spec)
  "Write the declaration for SPEC when cxml's cannot serve. A no-op
   otherwise, so the caller need not ask twice.

   Byte-identical to cxml's for the parts they share — same order,
   same quoting, same trailing newline — so turning this on adds
   `standalone` (or a version) and changes nothing else."
  (when (own-declaration-p spec)
    (format stream "<?xml version=\"~A\" encoding=\"~A\"~@[ standalone=\"~A\"~]?>~%"
            (or (xslt-output-spec-version spec) "1.0")
            (or (xslt-output-spec-encoding spec) "UTF-8")
            (case (xslt-output-spec-standalone spec)
              (:yes "yes")
              (:no "no")
              (t nil)))))

(defun make-terminal-sink (stream spec)
  "Terminal sink for the serialization chain. Encoding and the
   omit-xml-declaration knob live here — everything upstream just
   emits SAX events without caring what bytes come out.

   We use cxml's sink (not fxml's) because cxml-stp's stp:serialize
   emits events via the `sax:` generics, and the downstream proxies
   must be from the same package family. Mixing cxml-stp with
   fxml.sax:* silently drops events.

   For method=html we force omit-xml-declaration unconditionally
   (Serialization 3.1 §7.2): HTML4 documents must not start with
   `<?xml ...?>`.

   It is ALSO omitted when the spec asks for something cxml's
   declaration cannot say — see WRITE-XML-DECLARATION, which then
   writes it instead."
  (cxml:make-character-stream-sink
    stream
    :omit-xml-declaration-p
      (or (xslt-output-spec-omit-xml-declaration spec)
          (eq (xslt-output-spec-method spec) :html)
          (own-declaration-p spec))
    ;; INDENTATION IS NOT DELEGATED TO CXML. This read
    ;; `:indentation (and (xslt-output-spec-indent spec) 2)` until
    ;; 2026-08-18, and cxml's own docstring says why that was wrong:
    ;; "indentation as implemented currently changes the content model
    ;; unconditionally, and is usually helpful only for debugging
    ;; purposes." It is candid and it is accurate — cxml indents
    ;; through TEXT, so `<p>text <em>and</em> more</p>` came out as
    ;; five lines with whitespace injected into the character data.
    ;; XSLT §20's indent may not change the data, so a debug-grade
    ;; pretty-printer cannot implement it. See INDENT-RESULT-TREE.
    :indentation nil
    :canonical nil))

(defparameter *indent-width* 2
  "Spaces per level. Not specified by XSLT — Saxon uses 3, we use 2,
   and both are conformant. It is a DEFPARAMETER because the only
   thing that could make one right is matching something else.")

(defun %indent-whitespace (depth)
  (concatenate 'string
               (string #\Newline)
               (make-string (* *indent-width* depth) :initial-element #\Space)))

(defun indent-result-tree (node depth)
  "Insert whitespace text nodes into NODE for `indent=\"yes\"`.

   THE ONE RULE, and the reason this is a tree pass rather than a sink
   flag: whitespace goes in only where an element's children are ALL
   non-text. Around a text node it would change the data, and the data
   is not ours to change. Deciding that needs to know all of an
   element's children before writing any of them, which a streaming
   sink cannot do and a tree walk gets for free — we have the whole
   result tree here anyway.

   Elements inside mixed content are still visited: `<p>a <em><b/></em>
   b</p>` leaves `<p>` alone but may still indent inside `<em>`,
   because that decision is `<em>`'s own. Verified against SaxonC-HE
   rather than assumed."
  (when (typep node '(or stp:document stp:element))
    (let* ((children (stp:list-children node))
           (indentable (and children
                            (notany (lambda (c) (typep c 'stp:text)) children)
                            (typep node 'stp:element))))
      (cond
        (indentable
         (dolist (c children) (stp:detach c))
         (dolist (c children)
           (stp:append-child node (stp:make-text (%indent-whitespace (1+ depth))))
           (stp:append-child node c)
           (indent-result-tree c (1+ depth)))
         (stp:append-child node (stp:make-text (%indent-whitespace depth))))
        (t
         (dolist (c children) (indent-result-tree c depth))))))
  node)

(defun indented-copy (result-doc)
  "A COPY of RESULT-DOC with indentation whitespace inserted.

   A copy because SERIALIZE-RESULT must not mutate the tree it is
   handed — callers hold that document and one of them serialises it
   more than once. Paid only when `indent=\"yes\"`, which is opt-in."
  (let ((copy (stp:copy result-doc)))
    (indent-result-tree copy 0)
    copy))

(defun build-serializer-pipeline (stylesheet spec terminal)
  "Wrap TERMINAL in the proxies required by SPEC and STYLESHEET, and
   return the head of the chain. Stylesheet is needed so proxies can
   resolve referenced character-maps, attribute-sets, etc.

   Proxy insertion order: rules that REWRITE events (character-map)
   go INSIDE rules that observe them (empty-element policy). We
   build inside-out: the innermost wrapper is pushed first, so its
   events fire last, closest to the terminal sink.

   Read the layout top-to-bottom as the event flow from outer to
   inner:

     STP → [empty-element (xhtml/html only)]
          → [character-map (when any)]
          → terminal sink"
  (let ((head terminal))
    ;; Innermost of all: script/style raw text, html only. It must run
    ;; AFTER character maps have had their say (they are declared
    ;; substitutions and apply to the final serialization, script
    ;; content included), so it is pushed FIRST and therefore sits
    ;; closest to the sink. It converts characters to SAX:UNESCAPED,
    ;; which is a one-way door — nothing downstream can escape what it
    ;; has already decided not to escape, so nothing else may be below
    ;; it.
    (when (eq (xslt-output-spec-method spec) :html)
      (setf head (make-instance 'html-raw-text-proxy :chained-handler head)))
    ;; Innermost: character-map proxy (runs closest to the sink, so
    ;; any event-rewriting proxies above it see pre-substitution data).
    (let ((names (xslt-output-spec-use-character-maps spec)))
      (when names
        (let ((table (resolve-character-maps names (or (xslt-output-spec-owner spec) stylesheet))))
          (when (plusp (hash-table-count table))
            (setf head (make-instance 'character-map-proxy
                                      :substitutions table
                                      :chained-handler head))))))
    ;; Middle: CDATA-section wrapping. Sits ABOVE character-map so
    ;; substitutions happen BEFORE CDATA wrapping — which matches the
    ;; §20 ordering where character maps apply to the final
    ;; serialization (output-character replacements go OUTSIDE any
    ;; CDATA bracket they would've emitted).
    (let ((names (xslt-output-spec-cdata-section-elements spec)))
      (when names
        (setf head (make-instance 'cdata-sections-proxy
                                  :names names
                                  :chained-handler head))))
    ;; Middle-outer: html/xhtml meta injection. Sits ABOVE
    ;; empty-element-policy so that the empty-element accounting
    ;; sees the synthesized meta as an additional child of head
    ;; (correct: head is no longer empty after injection). Sits
    ;; BELOW the upstream STP serializer so the proxy receives
    ;; the head element via SAX and can splice in the meta event.
    ;;
    ;; INCLUDE-CONTENT-TYPE is consulted here — it was not until
    ;; 2026-08-18. The slot has been on the spec struct all along and
    ;; is carried through spec merging, so every layer looked wired;
    ;; nothing ever read it, and `include-content-type="no"` injected
    ;; the meta anyway. Found by the html parity cases, against Saxon,
    ;; which honours it. Same shape as the `standalone` gap: a value
    ;; with a home and no reader.
    (when (and (member (xslt-output-spec-method spec) '(:xhtml :html))
               (xslt-output-spec-include-content-type spec))
      (setf head (make-instance 'html-meta-injector
                                :encoding (or (xslt-output-spec-encoding spec)
                                              "UTF-8")
                                :chained-handler head)))
    ;; Outer: empty-element policy for xhtml/html.
    (when (member (xslt-output-spec-method spec) '(:xhtml :html))
      (setf head (make-instance 'empty-element-policy
                                :chained-handler head)))
    head))
