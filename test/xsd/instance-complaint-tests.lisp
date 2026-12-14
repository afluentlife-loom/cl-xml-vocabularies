;;;; instance-complaint-tests.lisp — VALIDATE-INSTANCE's complaints, word
;;;; for word.
;;;;
;;;; The validator's own bookkeeping was made cheaper on 2026-10-10 — a
;;;; complaint's path copied, not formatted (CHILD-PATH); an element's
;;;; text read without a string stream (VALIDATION-ELEMENT-TEXT); its
;;;; children listed only under a fixed value
;;;; (NOTE-ELEMENT-DECLARATION-COMPLAINTS); xs:boolean not looked up where
;;;; there is no xsi:nil (XSI-NIL-EFFECTIVE). None of it may change what
;;;; is reported, so one document that earns each kind of complaint is
;;;; held to the text it earned before, and the helpers to what they
;;;; returned.

(in-package #:cl-xml-vocabularies/xsd-test)

(defparameter *instance-complaint-schema*
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema'>
<xs:simpleType name='part'><xs:restriction base='xs:string'><xs:pattern value='[0-9]{3}-[A-Z]{2}'/></xs:restriction></xs:simpleType>
<xs:element name='doc'><xs:complexType><xs:sequence>
  <xs:element name='item' maxOccurs='unbounded'><xs:complexType><xs:sequence>
    <xs:element name='part' type='part' minOccurs='0' maxOccurs='unbounded'/>
    <xs:element name='fx' type='xs:string' fixed='abc' minOccurs='0' maxOccurs='unbounded'/>
    <xs:element name='nl' type='xs:integer' nillable='true' minOccurs='0' maxOccurs='unbounded'/>
    <xs:element name='nn' type='xs:integer' minOccurs='0' maxOccurs='unbounded'/>
    <xs:element name='sc' minOccurs='0' maxOccurs='unbounded'><xs:complexType><xs:simpleContent><xs:extension base='part'><xs:attribute name='a' type='xs:string'/></xs:extension></xs:simpleContent></xs:complexType></xs:element>
  </xs:sequence><xs:attribute name='code' type='part'/></xs:complexType></xs:element>
</xs:sequence></xs:complexType></xs:element></xs:schema>")

(defparameter *instance-complaint-document*
  (format nil "<doc xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>~%  <item code='12-AB'><part>123-AB</part><part>12-AB</part><part>12<!--c-->3-AB</part><part>1<!--c-->2-AB</part><fx>abc</fx><fx> abc </fx><fx>abd</fx><fx/><fx><part>123-AB</part></fx><nl xsi:nil='true'/><nl xsi:nil=' true '/><nl xsi:nil='true'>5</nl><nl xsi:nil='true'><part>123-AB</part></nl><nl xsi:nil='maybe'>5</nl><nl xsi:nil='false'>5</nl><nl>x</nl><nn xsi:nil='true'/><nn>7</nn><sc a='x'>123-AB</sc><sc><part>123-AB</part></sc><sc>12<part>3-AB</part></sc></item>~%  <item> ~c <part>123-AB</part>&#32;&#9;<part>123-AB</part></item>~%  <item><part>123-AB</part>zzz</item>~%  <item>&#160;<part>123-AB</part></item>~%</doc>" #\Tab)
  "Values that pass beside ones that do not: a pattern on an attribute and
   on elements (one of them two text nodes about a comment); a fixed
   value met, met after collapse, missed, defaulted and given element
   content; xsi:nil true, padded, with text, with an element, not a
   boolean, false, and on a declaration that is not nillable; simple
   content, alone and with an element child; and between the elements of
   element-only content, whitespace as written, whitespace by reference,
   a word, and a no-break space, which is no XML whitespace.")

(defparameter *instance-document-complaint-cases*
  (list "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema'>
<xs:element name='doc'><xs:complexType><xs:sequence>
  <xs:element name='item' maxOccurs='unbounded'><xs:complexType><xs:sequence>
    <xs:element name='k' type='xs:ID' minOccurs='0' maxOccurs='unbounded'/>
    <xs:element name='r' type='xs:IDREF' minOccurs='0' maxOccurs='unbounded'/>
    <xs:element name='rs' type='xs:IDREFS' minOccurs='0' maxOccurs='unbounded'/>
  </xs:sequence><xs:attribute name='id' type='xs:ID'/><xs:attribute name='ref' type='xs:IDREF'/></xs:complexType></xs:element>
</xs:sequence></xs:complexType></xs:element></xs:schema>"
        "<doc><item id='a1' ref='zz'><k>a1</k><k>b1</k><r>b1</r><r>nope</r><rs>a1 b1 gone</rs></item><item id='b1'><k>c1</k></item></doc>"
        '("/doc/item/@id: duplicate xs:ID value \"b1\""
          "/doc/item/@ref: xs:IDREF \"zz\" names no xs:ID in the document"
          "/doc/item/r/r: xs:IDREF \"nope\" names no xs:ID in the document"
          "/doc/item/rs/rs: xs:IDREF \"gone\" names no xs:ID in the document"))
  "(schema document expected): the DOCUMENT-level complaints (cvc-id), whose
   paths are kept through the walk and printed after it — the text 7bb60ecb
   gave, before CHILD-PATH's string was deferred (2026-10-10, afl-pf PF4).
   The first item's <k>a1</k> is no duplicate of its own id='a1' since
   internal record of 2026-11-23 (decision of 2026-11-23): an element's content ID binds its parent, the
   same item (XSD 1.1 Part 1 §3.17.5.2 [binding]; the W3C XSD suite's saxon
   id003.v01, valid); b1 is carried by two items, a duplicate.")

(defun test-instance-complaints ()
  (format t "~%=== VALIDATE-INSTANCE's complaints, word for word ===~%")
  (flet ((parse (xml)
           (cl-xml-vocabularies/dom:parse-xml (coerce xml '(simple-array character (*))))))
    (let ((vocab (xsd:walk-xsd-tree
                  (cl-xml-vocabularies/dom:document-element (parse *instance-complaint-schema*))))
          (expected '("/doc/item/@code: value \"12-AB\" violates PATTERN"
                      "/doc/item/part: value \"12-AB\" violates PATTERN of part"
                      "/doc/item/part: value \"12-AB\" violates PATTERN of part"
                      "/doc/item/fx: value \"abd\" is not the fixed value \"abc\""
                      "/doc/item/fx: element content under a fixed value constraint"
                      "/doc/item/fx: element content in a simple type"
                      "/doc/item/nl: xsi:nil='true' on an element with content"
                      "/doc/item/nl: xsi:nil='true' on an element with content"
                      "/doc/item/nl/@xsi:nil: value \"maybe\" is not a valid xs:boolean"
                      "/doc/item/nl: value \"x\" violates LEXICAL-FORM of integer"
                      "/doc/item/nn: xsi:nil on an element whose declaration is not nillable"
                      "/doc/item/sc: element content in a simple-content type"
                      "/doc/item/sc: value \"\" violates PATTERN of part"
                      "/doc/item/sc: element content in a simple-content type"
                      "/doc/item/sc: value \"12\" violates PATTERN of part"
                      "/doc/item: text content in an element-only type"
                      "/doc/item: text content in an element-only type")))
      (xsd::finalise-vocabulary vocab)
      (dolist (flag '(t nil))
        (check (format nil "the complaints of one document, octet route ~:[off~;on~]" flag)
               (let ((xsd:*settle-by-octets* flag))
                 (nth-value 0 (xsd:validate-instance (parse *instance-complaint-document*)
                                                     (list vocab) :mode :strict)))
               expected)))
    ;; the helpers, each to what it returned before
    ;; CHILD-PATH answers a path that PRINTS as the string it returned
    ;; before (2026-10-10, afl-pf PF4: the string is made only when a
    ;; complaint prints it) — under ~a, ~s, and the pretty printer
    (check "CHILD-PATH: the child's name after a slash"
           (format nil "~a" (xsd::child-path "/doc/item" "part")) "/doc/item/part")
    (check "CHILD-PATH: under the root" (format nil "~a" (xsd::child-path "" "doc")) "/doc")
    (check "CHILD-PATH: what is no string, as ~a prints it"
           (format nil "~a" (xsd::child-path "/doc" :item)) "/doc/ITEM")
    (check "CHILD-PATH: a child of a child"
           (format nil "~a" (xsd::child-path (xsd::child-path "/doc" "item") "part")) "/doc/item/part")
    (check "CHILD-PATH: ~s writes the string ~s wrote"
           (format nil "~s" (xsd::child-path (xsd::child-path "/doc" "item") "part")) "\"/doc/item/part\"")
    (destructuring-bind (schema document expected) *instance-document-complaint-cases*
      (let ((vocab (xsd:walk-xsd-tree (cl-xml-vocabularies/dom:document-element (parse schema)))))
        (xsd::finalise-vocabulary vocab)
        (dolist (flag '(t nil))
          (check (format nil "the document-level (cvc-id) complaints, octet route ~:[off~;on~]" flag)
                 (let ((xsd:*settle-by-octets* flag))
                   (nth-value 3 (xsd:validate-instance (parse document) (list vocab) :mode :strict)))
                 expected))))
    (check "CHILD-PATH: the pretty printer writes it the same"
           (let ((*print-pretty* t) (*print-right-margin* 8))
             (format nil "~a: ~a" (xsd::child-path (xsd::child-path "/doc" "item") "part") "x"))
           "/doc/item/part: x")
    (dolist (row '(("<v>abc</v>" "abc" "one text node")
                   ("<v/>" "" "none")
                   ("<v>12<!--c-->3</v>" "123" "two about a comment")
                   ("<v>1<!--c-->2<?p q?>3</v>" "123" "three")
                   ("<v>a&amp;b</v>" "a&b" "a reference expanded")
                   ("<v>a<w>inner</w>b</v>" "ab" "an element child's text is not its own")))
      (check (format nil "VALIDATION-ELEMENT-TEXT: ~a" (third row))
             (xsd::validation-element-text
              (cl-xml-vocabularies/dom:document-element (parse (first row))))
             (second row)))
    (dolist (row (list '("" t "empty") '("a" t "a word") '("a b c" t "single spaces")
                       '(" a" nil "a leading space") '("a " nil "a trailing space")
                       '("a  b" nil "two spaces") '(" " nil "one space alone")
                       (list (format nil "a~cb" #\Tab) nil "a tab")
                       (list (format nil "a~cb" #\Newline) nil "a newline")
                       (list (format nil "a~cb" #\Return) nil "a return")))
      (check (format nil "WHITE-SPACE-COLLAPSED-P: ~a" (third row))
             (xsd::white-space-collapsed-p (first row)) (second row))
      (check (format nil "collapse of ~a is what splitting and joining made" (third row))
             (xsd::apply-white-space-facet (first row) (xt "token"))
             (format nil "~{~a~^ ~}" (xsd::split-whitespace (first row)))))))

(defun test-node-content-questions ()
  "NAV:NODE-HAS-ELEMENT-CHILD-P and NAV:NODE-WHITESPACE-ONLY-P answer from
   a scaffold's record columns and octets what the validator asked by
   listing an element's children and making a text node's string
   (2026-10-10). Each is held to the question as it was asked."
  (format t "~%=== a node's content, asked without its children or its string ===~%")
  (flet ((root (xml)
           (cl-xml-vocabularies/dom:document-element
            (cl-xml-vocabularies/dom:parse-xml (coerce xml '(simple-array character (*))))))
         ;; the same document as a piece tree: no scaffold node, so each
         ;; question is asked the way it was
         (piece-root (xml)
           (cl-xml-vocabularies/dom:document-element
            (cl-xml-vocabularies/dom:pd-from-scaffold
             (cl-xml-vocabularies/dom:parse-xml (coerce xml '(simple-array character (*)))))))
         (listed-element-p (node)
           (and (find :element (cl-xml-vocabularies/dom:child-nodes node)
                      :key #'cl-xml-vocabularies/dom:node-type)
                t))
         (string-whitespace-p (node)
           (every (lambda (ch) (member ch '(#\Space #\Tab #\Newline #\Return)))
                  (cl-xml-vocabularies/dom:string-value node))))
    (dolist (row '(("<v>abc</v>" nil "text alone")
                   ("<v/>" nil "nothing")
                   ("<v a='1'>abc</v>" nil "an attribute is no child")
                   ("<v><!--c--><?p q?>abc</v>" nil "a comment and a processing instruction")
                   ("<v><w/></v>" t "one element")
                   ("<v>a<w/>b</v>" t "an element between text")
                   ("<v><!--c-->a<w>x</w></v>" t "an element last")
                   ("<v>a<w><x/></w></v>" t "an element with its own")))
      (check (format nil "NODE-HAS-ELEMENT-CHILD-P: ~a" (third row))
             (cl-xml-vocabularies/dom:node-has-element-child-p (root (first row)))
             (second row))
      (check (format nil "NODE-HAS-ELEMENT-CHILD-P, a piece tree's: ~a" (third row))
             (cl-xml-vocabularies/dom:node-has-element-child-p (piece-root (first row)))
             (second row)))
    (dolist (row (list '("<v>   </v>" t "spaces")
                       (list (format nil "<v> ~c~% </v>" #\Tab) t "a tab and a newline")
                       '("<v>&#32;&#9;&#10;&#13;</v>" t "the four by reference")
                       '("<v/>" t "nothing at all")
                       '("<v> a </v>" nil "a letter among spaces")
                       '("<v>&#160;</v>" nil "a no-break space by reference")
                       (list (format nil "<v>~c</v>" (code-char 160)) nil "a no-break space as written")
                       (list (format nil "<v> ~c </v>" (code-char #x3000)) nil "an ideographic space")
                       '("<v>&#x2028;</v>" nil "a line separator")))
      (dolist (piece '(nil t))
        (let* ((v (if piece (piece-root (first row)) (root (first row))))
               (text (first (cl-xml-vocabularies/dom:child-nodes v))))
          (check (format nil "NODE-WHITESPACE-ONLY-P~:[~;, a piece tree's~]: ~a"
                         piece (third row))
                 (and (cl-xml-vocabularies/dom:node-whitespace-only-p (or text v)) t)
                 (second row)))))
    ;; every element and text node of documents of all sorts of content
    (let ((elements 0) (with-element 0) (wrong 0) (texts 0) (whitespace 0) (wrong-text 0))
      (labels ((walk (element)
                 (incf elements)
                 (let ((want (listed-element-p element)))
                   (when want (incf with-element))
                   (unless (eq want (cl-xml-vocabularies/dom:node-has-element-child-p element))
                     (incf wrong)))
                 (dolist (c (cl-xml-vocabularies/dom:child-nodes element))
                   (case (cl-xml-vocabularies/dom:node-type c)
                     (:element (walk c))
                     (:text
                      (incf texts)
                      (let ((want (string-whitespace-p c)))
                        (when want (incf whitespace))
                        (unless (eq want (and (cl-xml-vocabularies/dom:node-whitespace-only-p c) t))
                          (incf wrong-text))))))))
        (dotimes (seed 40)
          (let ((xml (octet-settle-instance (1+ seed) 12)))
            (walk (root xml))
            ;; and indented: a newline and spaces wherever two tags meet
            (walk (root (with-output-to-string (out)
                          (loop for start = 0 then (1+ at)
                                for at = (search "><" xml :start2 start)
                                do (write-string xml out :start start :end (if at (1+ at) (length xml)))
                                   (if at (format out "~%  ") (return))))))))
        (walk (root *instance-complaint-document*)))
      (format t "  (~d elements, ~d with element children; ~d text nodes, ~d whitespace alone)~%"
              elements with-element texts whitespace)
      (check "elements asked, some with element children and most without"
             (list (> elements 10000) (> with-element 400) (< with-element (floor elements 4)))
             '(t t t))
      (check "NODE-HAS-ELEMENT-CHILD-P is the listed children's answer for each" wrong 0)
      (check "text nodes asked, some whitespace alone and most not"
             (list (> texts 8000) (> whitespace 100) (< whitespace (floor texts 2)))
             '(t t t))
      (check "NODE-WHITESPACE-ONLY-P is the string's answer for each" wrong-text 0))))
