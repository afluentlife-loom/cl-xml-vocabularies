;;;; html-parser.lisp — THE SEAM between fn:parse-html and an HTML parser.
;;;;
;;;; WHY A SEAM. spec:fn-40#html-xdm-mapping “XDM Mapping from HTML DOM Nodes” (QT4 CG Editor's Draft of 15 September
;;;; 2026, specs/functions-and-operators-40.xml) defines fn:parse-html as
;;;; two phases — `The lexical HTML … is parsed into an HTML DOM as defined
;;;; by the HTML5 specification' and `The resulting DOM is converted to an
;;;; XDM tree' — and leaves the parser to the implementation: `An
;;;; implementation may define additional options to control aspects of the
;;;; HTML parsing algorithm, including the selection of a specific HTML
;;;; parsing library' (spec:fn-40#func-parse-html “fn:parse-html”). Which parser is a decision this engine
;;;; expects to change (David, 2026-10-14: `implement our own full
;;;; xhtml-5'), so it sits behind ONE door: PARSE-HTML-DOCUMENT, the only
;;;; function fn:parse-html and fn:html-doc call, dispatching
;;;; HTML-PARSER-PARSE on *HTML-PARSER*. A parser is a new method on that
;;;; generic and a new value of that variable, and nothing else.
;;;;
;;;; This file is in the core DOM system and depends on no parser: the one
;;;; backend today, over cl-html5-parser, is src/dom/html5-xdm.lisp in the
;;;; optional system cl-xml-vocabularies/dom-html5, which installs itself.
;;;;
;;;; WHAT A BACKEND ANSWERS: a document node of a tree the navigator walks,
;;;; already MAPPED by spec:fn-40#html-xdm-mapping “XDM Mapping from HTML DOM Nodes”'s rules — the parser decides the HTML DOM,
;;;; the mapping is the specification's. The one mapping rule every backend
;;;; shares is here, HTML-XDM-NCNAME (spec:fn-40#html-node-name-accessor “node-name Accessor”'s names).

(in-package #:cl-xml-vocabularies/dom)

(defgeneric html-parser-parse (parser input &key encoding fail-on-error base-uri)
  (:documentation
   "Parse INPUT — a string, or a vector of octets — as an HTML document with
    PARSER and answer the document node of the XDM tree spec:fn-40#html-xdm-mapping “XDM Mapping from HTML DOM Nodes”
    maps the HTML DOM to. ENCODING is fn:parse-html's `encoding' option (a
    string or NIL), FAIL-ON-ERROR its `fail-on-error', BASE-URI the
    document's base URI or NIL. A failure is signalled as err:FODC0011,
    `if the content of $value is not a well-formed HTML document. This
    includes the case where $value cannot be decoded using the specified
    encoding.'"))

(defvar *html-parser* nil
  "The HTML parser PARSE-HTML-DOCUMENT dispatches HTML-PARSER-PARSE on: an
   object some backend specialises the generic for, NIL when no backend
   is loaded. The cl-html5-parser backend (html5-xdm.lisp) sets it when
   it loads; another backend sets it to its own object.")

(defun parse-html-document (input &key encoding fail-on-error base-uri)
  "THE ONE DOOR from the engine to an HTML parser (see the file header):
   INPUT parsed by *HTML-PARSER*. Every caller that turns HTML into an XDM
   tree for spec:fn-40#html-functions “Functions on HTML Data” comes through here."
  (unless *html-parser*
    (error "err:FODC0011 — no HTML parser is loaded (load cl-xml-vocabularies/dom-html5)"))
  (html-parser-parse *html-parser* input
                     :encoding encoding :fail-on-error fail-on-error :base-uri base-uri))

(defun html-xdm-ncname (name)
  "NAME as an NCName by spec:fn-40#html-node-name-accessor “node-name Accessor”: `If the local name contains a
   character that is not a valid XML NameStartChar or NameChar, then an
   implementation-defined replacement string is used. The result must be a
   valid NCName.' The replacement is the one the draft's note names, the
   HTML standard's `Unnnnnn escape sequence. That would map : to U00003A.'
   — each character an NCName may not hold where it stands, as U and six
   upper-case hexadecimal digits. A name that is an NCName is answered
   unchanged."
  (if (cl-xml-vocabularies/xml-names:ncname-p name)
      name
      (with-output-to-string (out)
        (loop for c across name
              for first = t then nil
              do (if (if first
                         (cl-xml-vocabularies/xml-names:ncname-start-char-p c)
                         (cl-xml-vocabularies/xml-names:ncname-char-p c))
                     (write-char c out)
                     (format out "U~:@(~6,'0X~)" (char-code c)))))))
