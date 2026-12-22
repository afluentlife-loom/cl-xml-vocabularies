;;;; html5-xdm.lisp — the cl-html5-parser BACKEND of the HTML-parser seam
;;;; (html-parser.lisp): cl-html5-parser's HTML DOM, mapped to an XDM tree
;;;; by spec:fn-40#html-xdm-mapping “XDM Mapping from HTML DOM Nodes” (QT4 CG Editor's Draft of 15 September 2026).
;;;;
;;;; THE STRATEGY is the draft's first: `Parse the HTML to an HTML DOM and
;;;; then convert the HTML DOM to an XDM node tree' (spec:fn-40#html-xdm-mapping “XDM Mapping from HTML DOM Nodes”). The tree is
;;;; this engine's own piece table, built through the event sink, so a
;;;; parsed HTML document is an ordinary document to every consumer. The
;;;; facade over the same DOM (html5-navigator.lisp, DOM:PARSE-HTML) is
;;;; untouched and keeps its own naming for tools/spec-convert.lisp's
;;;; stylesheets; it is not fn:parse-html's door.
;;;;
;;;; This file is the ONLY place the engine reads cl-html5-parser for
;;;; fn:parse-html. Another parser is another backend beside it.

(in-package #:cl-xml-vocabularies/dom)

(defclass cl-html5-parser-backend () ()
  (:documentation
   "The HTML parser of the seam backed by cl-html5-parser, `a port of the
    Python library html5lib' (its README): the WHATWG tree-construction
    algorithm as html5lib had it in 2019 — scripting enabled, and no
    template insertion mode, `main', `rb' or `rtc' rules (measured against
    QT4 misc/HtmlTestSuite, report-s2-html, 2026-10-14). The corrections
    below (*HTML5-WHATWG-CORRECTIONS*) take the scripting-disabled, ruby,
    `main' and duplicate-attribute rules; template stays the library's."))

;;; ------------------------------------------------------------------
;;; WHATWG CORRECTIONS. The library's tree construction is html5lib's of
;;; 2019, and four of its rules differ from the HTML (Living) Standard's
;;; parsing chapter (not tracked in specs/; section numbers as the
;;; standard has them in 2026) where QT4 misc/HtmlTestSuite measures the
;;; difference. Each is a method ON the library's own phase generics,
;;; and acts only while *HTML5-WHATWG-CORRECTIONS* is true — which this
;;; backend binds around its parse, so DOM:PARSE-HTML's facade
;;; (html5-navigator.lisp, tools/spec-convert.lisp's reader) parses as it
;;; always did. The library's internals are named here and nowhere else;
;;; a parser of our own replaces this section with the backend.
;;;
;;; NOT corrected: the template element. HTML Standard §13.2.6.4.4
;;; `in head' gives it its own insertion mode, but the mode also needs
;;; template among the scope boundaries (HTML Standard §13.2.4.2 `has an
;;; element in scope') and in `reset the insertion mode appropriately'
;;; (HTML Standard §13.2.4.1),
;;; both closed functions of the library, so a mode added here would
;;; pop templates through scopes it cannot see (QT4 html-test-1101,
;;; booked).
;;; ------------------------------------------------------------------

(defvar *html5-whatwg-corrections* nil
  "True while this backend parses for fn:parse-html: the library's phase
   generics then take the HTML Living Standard's rules for the scripting
   flag, ruby, `main' and duplicate attributes (the methods below).")

(defun %html5-generate-implied-end-tags (&optional except)
  "HTML Standard §13.2.6.3: `while the current node is a dd
   element, a dt element, an li element, an optgroup element, an option
   element, a p element, an rb element, an rp element, an rt element, or
   an rtc element, the user agent must pop the current node off the stack
   of open elements' — EXCEPT a name the caller excludes. The library's
   own list lacks rb and rtc."
  (loop for node = (html5-parser::last-open-element)
        for name = (and node (html5-parser:node-name node))
        while (and name (not (equal name except))
                   (member name '("dd" "dt" "li" "optgroup" "option" "p" "rb" "rp" "rt" "rtc")
                           :test #'string=))
        do (html5-parser::pop-end (slot-value html5-parser::*parser* 'html5-parser::open-elements))))

(defmethod html5-parser::%process-start-tag :around (html5-parser::*phase* token)
  "HTML Standard §13.2.5.33 (attribute name state): `if there is
   already an attribute on the token with the exact same name, then this
   is a duplicate-attribute parse error and the new attribute must be
   removed from the token'. The library reports the error and keeps both;
   its own removal (NORMALIZE-TOKEN) tests a key its tokens never carry,
   so the element took the LAST. The first is kept here, in every phase,
   before any handler reads the token.

   And, whatever the corrections, a start tag that would open an element
   past *DOCUMENT-DEPTH-LIMIT* open elements is refused
   (REFUSE-PAST-DOCUMENT-DEPTH, err:XPDY0130): the copy into the engine's
   tree recurses once a level, and its stack ran out at 20,000 nested divs,
   fatally when it ran out while allocating (internal record of 2026-12-15, internal record of 2026-12-15). The
   library's open elements are a list, so counting them is as dear as the
   library's own append to it."
  (refuse-past-document-depth
   (1+ (length (slot-value html5-parser::*parser* 'html5-parser::open-elements))))
  (when *html5-whatwg-corrections*
    (setf (getf token :data)
          (remove-duplicates (getf token :data) :key #'car :test #'equal :from-end t)))
  (call-next-method))

(defmethod html5-parser::%process-start-tag :around ((html5-parser::*phase* (eql :in-head)) token)
  "HTML Standard §13.2.6.4.4 `in head': `A start tag whose tag name
   is \"noscript\", if the scripting flag is disabled — Insert an HTML
   element for the token. Switch the insertion mode to \"in head
   noscript\".' The flag is disabled: HTML Standard §13.2.4.5 sets it `enabled' only
   `if scripting was enabled for the Document with which the parser is
   associated', and fn:parse-html's document runs no script. The library
   took the enabled branch (raw text)."
  (if (and *html5-whatwg-corrections* (equal (getf token :name) "noscript"))
      (progn (html5-parser::insert-element token)
             (setf (html5-parser::parser-phase html5-parser::*parser*) :in-head-noscript)
             nil)
      (call-next-method)))

(defmethod html5-parser::%process-start-tag :around ((html5-parser::*phase* (eql :in-body)) token)
  "HTML Standard §13.2.6.4.7 `in body', the start tags the library
   predates or reads with scripting enabled:
   - `noscript', scripting disabled, is `any other start tag' (the
     library's raw text is the `if the scripting flag is enabled' row);
   - `dialog', `main' and `search' are among the tags whose rule is `If
     the stack of open elements has a p element in button scope, then
     close a p element. Insert an HTML element for the token.';
   - `rb', `rtc': `If the stack of open elements has a ruby element in
     scope, then generate implied end tags. If the current node is not now
     a ruby element, this is a parse error. Insert an HTML element';
   - `rp', `rt': the same, `generate implied end tags, except for rtc
     elements', and the current node may be an rtc or a ruby element."
  (let ((name (getf token :name)))
    (cond ((not *html5-whatwg-corrections*) (call-next-method))
          ((equal name "noscript") (html5-parser::start-tag-other token :phase :in-body))
          ((member name '("dialog" "main" "search") :test #'string=)
           (html5-parser::start-tag-close-p token :phase :in-body))
          ((member name '("rb" "rtc" "rp" "rt") :test #'string=)
           (let ((rtc-kept (member name '("rp" "rt") :test #'string=)))
             (when (html5-parser::element-in-scope "ruby")
               (%html5-generate-implied-end-tags (and rtc-kept "rtc"))
               (unless (member (html5-parser:node-name (html5-parser::last-open-element))
                               (if rtc-kept '("rtc" "ruby") '("ruby")) :test #'string=)
                 (html5-parser::perror :expected-ruby-tag)))
             (html5-parser::insert-element token)
             nil))
          (t (call-next-method)))))

(defmethod html5-parser::%process-end-tag :around ((html5-parser::*phase* (eql :in-body)) token)
  "HTML Standard §13.2.6.4.7 `in body': end tags `dialog', `main'
   and `search' are among those whose rule closes the element if it is in
   scope (the library's END-TAG-BLOCK)."
  (if (and *html5-whatwg-corrections*
           (member (getf token :name) '("dialog" "main" "search") :test #'string=))
      (html5-parser::end-tag-block token :phase :in-body)
      (call-next-method)))

;;; HTML Standard §13.2.6.4.5, the `in head noscript' insertion
;;; mode, which the library leaves unimplemented (`If we implement a
;;; parser for which scripting is disabled we need to implement this
;;; phase'). Its `anything else': `Parse error. Pop the current node
;;; (which will be a noscript element) from the stack of open elements;
;;; the new current node will be a head element. Switch the insertion mode
;;; to "in head". Reprocess the token.'

(defun %html5-noscript-anything-else ()
  (html5-parser::perror :unexpected-token-in-head-noscript)
  (html5-parser::pop-end (slot-value html5-parser::*parser* 'html5-parser::open-elements))
  (setf (html5-parser::parser-phase html5-parser::*parser*) :in-head))

(defmethod html5-parser::%process-start-tag ((html5-parser::*phase* (eql :in-head-noscript)) token)
  "`A start tag whose tag name is \"html\"': the in body rules; `basefont',
   `bgsound', `link', `meta', `noframes', `style': the in head rules;
   `head', `noscript': parse error, ignored; anything else."
  (let ((name (getf token :name)))
    (cond ((equal name "html") (html5-parser::process-start-tag token :phase :in-body))
          ((member name '("basefont" "bgsound" "link" "meta" "noframes" "style") :test #'string=)
           (html5-parser::process-start-tag token :phase :in-head))
          ((member name '("head" "noscript") :test #'string=)
           (html5-parser::perror :unexpected-start-tag-ignored :name name)
           nil)
          (t (%html5-noscript-anything-else) token))))

(defmethod html5-parser::%process-end-tag ((html5-parser::*phase* (eql :in-head-noscript)) token)
  "`An end tag whose tag name is \"noscript\"': pop it, `switch the
   insertion mode to \"in head\"'; `br': anything else; any other end tag:
   parse error, ignored."
  (let ((name (getf token :name)))
    (cond ((equal name "noscript")
           (html5-parser::pop-end (slot-value html5-parser::*parser* 'html5-parser::open-elements))
           (setf (html5-parser::parser-phase html5-parser::*parser*) :in-head)
           nil)
          ((equal name "br") (%html5-noscript-anything-else) token)
          (t (html5-parser::perror :unexpected-end-tag :name name) nil))))

(defmethod html5-parser::%process-space-characters ((html5-parser::*phase* (eql :in-head-noscript)) token)
  "Whitespace: `Process the token using the rules for the \"in head\"
   insertion mode'."
  (html5-parser::process-space-characters token :phase :in-head))

(defmethod html5-parser::%process-characters ((html5-parser::*phase* (eql :in-head-noscript)) token)
  "Any other character: anything else."
  (%html5-noscript-anything-else)
  token)

(defmethod html5-parser::%process-eof ((html5-parser::*phase* (eql :in-head-noscript)) token)
  "End of file: anything else — T asks the library to reprocess the EOF."
  (declare (ignore token))
  (%html5-noscript-anything-else)
  t)

(defun %html5-xdm-attribute (qname ns value)
  "Emit the attribute the parser holds as QNAME in namespace NS, by F&O 4.0
   spec:fn-40#html-node-name-accessor “node-name Accessor”: an `allowed xlink, xml, or xmlns attribute name' — one the
   parser itself split, in foreign content, and gave a namespace — keeps
   its prefix and namespace; any other name, `xml:lang' on an HTML element
   among them, is a no-namespace local name made an NCName
   (HTML-XDM-NCNAME). An attribute named `id' whose value `is castable to
   an xs:NCName' is an ID (spec:fn-40#html-is-id-accessor “is-id Accessor”)."
  (let ((colon (position #\: qname)))
    (if ns
        (sink-attribute ns (if colon (subseq qname (1+ colon)) qname)
                        (and colon (subseq qname 0 colon)) value)
        (sink-attribute "" (html-xdm-ncname qname) nil value)))
  (when (and (null ns) (string= qname "id")
             (cl-xml-vocabularies/xml-names:ncname-p
              (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) value)))
    (mark-current-attribute-id-kind *sink* "" "id" :id)))

(defun %html5-xdm-node (node)
  "Emit NODE of the parser's DOM and its subtree, by spec:fn-40#html-xdm-mapping “XDM Mapping from HTML DOM Nodes”: an
   element under its name made an NCName (spec:fn-40#html-node-name-accessor “node-name Accessor”) in the namespace the
   parser gave it; namespace declarations `filtered out' of its attributes
   (spec:fn-40#html-attributes-accessor “attributes Accessor”); text and comments as they are (the builder merges adjacent
   text, spec:fn-40#html-text-node-string-construction “Text node string construction”); the document type, which XDM has no node for,
   dropped."
  (typecase node
    (html5-parser::element
     (sink-start-element (or (html5-parser:node-namespace node) "")
                         (html-xdm-ncname (html5-parser:node-name node)) nil)
     (html5-parser:element-map-attributes
      (lambda (qname ns value)
        (unless (%html5-declaration-p qname ns)
          (%html5-xdm-attribute qname ns value)))
      node)
     (html5-parser:element-map-children #'%html5-xdm-node node)
     (sink-end-element))
    (html5-parser::text-node (sink-text (html5-parser:node-value node)))
    (html5-parser::comment-node (sink-comment (html5-parser:node-value node)))
    (t nil)))

(defun %html5-xdm-input (input encoding)
  "INPUT as cl-html5-parser takes it, with the encoding it is to be decoded
   under: a string as it is (`no decoding is needed'); octets with the
   `encoding' option as `the user instructing the user agent to override
   the document's character encoding' (spec:fn-40#func-parse-html “fn:parse-html”), err:FODC0011 for
   a name the parser does not know."
  (cond ((stringp input) (values input nil))
        ((null encoding) (values input nil))
        ((html5-parser::find-encoding encoding) (values input (html5-parser::find-encoding encoding)))
        (t (error "err:FODC0011 — fn:parse-html: ~s is not an encoding this parser knows" encoding))))

(defun %html-parser-parse-1 (input encoding fail-on-error base-uri)
  "HTML-PARSER-PARSE's body for the cl-html5-parser backend: parse INPUT and
   copy the result into an XDM document."
  (multiple-value-bind (source override) (%html5-xdm-input input encoding)
    (multiple-value-bind (dom errors)
        (handler-case (let ((*html5-whatwg-corrections* t))
                        (html5-parser:parse-html5 source :encoding override))
          ;; the depth limit is the engine's, not the input's malformation:
          ;; it keeps its own code, XPDY0130 (internal record of 2026-12-15)
          (implementation-limit-exceeded (e) (error e))
          (error (e)
            (error "err:FODC0011 — fn:parse-html: the input cannot be read as HTML: ~a" e)))
      ;; `fail-on-error' true: `A parsing error should result in the function
      ;; failing with a dynamic error.' The parser does not stop at one — its
      ;; strict mode records them as its lenient mode does — so the list it
      ;; answers is asked.
      (when (and fail-on-error errors)
        (error "err:FODC0011 — fn:parse-html: the input is not a well-formed HTML document (~(~a~)~@[ and ~d more~])"
               (first (first errors)) (and (rest errors) (length (rest errors)))))
      (%html5-xdm-document dom base-uri))))

(defmethod html-parser-parse ((parser cl-html5-parser-backend) input
                              &key encoding fail-on-error base-uri)
  ;; the parse and the copy recurse on depth; a host that raised the depth
  ;; limit past what the stack holds gets XPDY0130, an ERROR (internal record of 2026-12-15)
  (call-converting-stack-exhaustion
   (lambda () (%html-parser-parse-1 input encoding fail-on-error base-uri))))

(defun %html5-xdm-document (dom base-uri)
  "The XDM document node of the parser's document DOM, built through the
   event sink into a piece table."
  (let ((builder (make-piece-builder)))
    (let ((*sink* builder))
      (html5-parser:element-map-children #'%html5-xdm-node dom))
    (let ((document (piece-builder-root builder)))
      (when base-uri (setf (base-uri document) base-uri))
      document)))

(setf *html-parser* (make-instance 'cl-html5-parser-backend))
