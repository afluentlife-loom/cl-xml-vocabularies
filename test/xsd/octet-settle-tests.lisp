;;;; octet-settle-tests.lisp — a value's verdict asked of its octets.
;;;;
;;;; VALIDATE-INSTANCE asks OCTETS-SETTLE-TYPE-P before it makes a value's
;;;; string: a string-family type judged by patterns alone is matched over
;;;; the UTF-8 octets the scaffold keeps (NAV:NODE-CONTENT-OCTETS). The
;;;; octet route may only ever answer for a value the string route accepts,
;;;; so the test is the two routes held against each other:
;;;;   1. NODE-CONTENT-OCTETS: a range it gives is the node's string;
;;;;   2. which values the octets settle, case by case;
;;;;   3. whole documents of valid and invalid values: the same violations
;;;;      with XSD:*SETTLE-BY-OCTETS* on and off.

(in-package #:cl-xml-vocabularies/xsd-test)

(defparameter *octet-settle-schema*
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema'>
<xs:simpleType name='part'><xs:restriction base='xs:string'><xs:pattern value='[0-9]{3}-[A-Z]{2}'/></xs:restriction></xs:simpleType>
<xs:simpleType name='partX'><xs:restriction base='part'><xs:pattern value='.*-X.'/></xs:restriction></xs:simpleType>
<xs:simpleType name='two'><xs:restriction base='xs:string'><xs:pattern value='a+'/><xs:pattern value='b+'/></xs:restriction></xs:simpleType>
<xs:simpleType name='tok'><xs:restriction base='xs:token'><xs:pattern value='\\d{4}-\\d{2}-\\d{2}'/></xs:restriction></xs:simpleType>
<xs:simpleType name='toks'><xs:restriction base='xs:token'><xs:pattern value='\\p{L}+( \\p{L}+)*'/></xs:restriction></xs:simpleType>
<xs:simpleType name='norm'><xs:restriction base='xs:normalizedString'><xs:pattern value='[a-z ]*'/></xs:restriction></xs:simpleType>
<xs:simpleType name='dbl'><xs:restriction base='xs:token'><xs:pattern value='a\\s\\sb'/></xs:restriction></xs:simpleType>
<xs:simpleType name='tab'><xs:restriction base='xs:normalizedString'><xs:pattern value='a\\tb'/></xs:restriction></xs:simpleType>
<xs:simpleType name='lead'><xs:restriction base='xs:token'><xs:pattern value='\\sa'/></xs:restriction></xs:simpleType>
<xs:simpleType name='trail'><xs:restriction base='xs:token'><xs:pattern value='a\\s'/></xs:restriction></xs:simpleType>
<xs:simpleType name='word'><xs:restriction base='xs:string'><xs:pattern value='\\p{L}+'/><xs:maxLength value='6'/></xs:restriction></xs:simpleType>
<xs:simpleType name='colour'><xs:restriction base='xs:string'><xs:enumeration value='red'/><xs:enumeration value='blue'/></xs:restriction></xs:simpleType>
<xs:simpleType name='num'><xs:restriction base='xs:integer'><xs:pattern value='[0-9]{2}'/><xs:maxInclusive value='50'/></xs:restriction></xs:simpleType>
<xs:simpleType name='num2'><xs:restriction base='xs:integer'><xs:pattern value='.+'/></xs:restriction></xs:simpleType>
<xs:simpleType name='day'><xs:restriction base='xs:date'><xs:pattern value='.+'/></xs:restriction></xs:simpleType>
<xs:simpleType name='names'><xs:list itemType='xs:NCName'/></xs:simpleType>
<xs:simpleType name='either'><xs:union memberTypes='xs:integer part'/></xs:simpleType>
<xs:simpleType name='key'><xs:restriction base='xs:ID'><xs:pattern value='k.*'/></xs:restriction></xs:simpleType>
<xs:element name='root'><xs:complexType><xs:sequence>
 <xs:element name='row' maxOccurs='unbounded'><xs:complexType><xs:sequence>
   <xs:element name='e' maxOccurs='unbounded'><xs:complexType><xs:simpleContent><xs:extension base='xs:string'>
     <xs:attribute name='part' type='part'/><xs:attribute name='partX' type='partX'/><xs:attribute name='two' type='two'/>
     <xs:attribute name='tok' type='tok'/><xs:attribute name='toks' type='toks'/><xs:attribute name='norm' type='norm'/>
     <xs:attribute name='word' type='word'/><xs:attribute name='colour' type='colour'/><xs:attribute name='num' type='num'/>
     <xs:attribute name='num2' type='num2'/><xs:attribute name='flag' type='xs:boolean'/><xs:attribute name='day' type='day'/>
     <xs:attribute name='names' type='names'/><xs:attribute name='either' type='either'/><xs:attribute name='key' type='key'/>
     <xs:attribute name='ref' type='xs:IDREF'/><xs:attribute name='nc' type='xs:NCName'/><xs:attribute name='s' type='xs:string'/>
     <xs:attribute name='lang' type='xs:language'/><xs:attribute name='fix' type='part' fixed='123-AB'/>
   </xs:extension></xs:simpleContent></xs:complexType></xs:element>
   <xs:element name='part' type='part' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='tok' type='tok' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='toks' type='toks' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='norm' type='norm' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='word' type='word' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='num' type='num' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='key' type='key' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='nc' type='xs:NCName' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='s' type='xs:string' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='dbl' type='dbl' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='tab' type='tab' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='lead' type='lead' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='trail' type='trail' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='num2' type='num2' minOccurs='0' maxOccurs='unbounded'/>
   <xs:element name='sc' minOccurs='0' maxOccurs='unbounded'><xs:complexType><xs:simpleContent><xs:extension base='partX'><xs:attribute name='a' type='xs:string'/></xs:extension></xs:simpleContent></xs:complexType></xs:element>
  </xs:sequence></xs:complexType></xs:element>
</xs:sequence></xs:complexType></xs:element></xs:schema>"
  "Types the octets can settle (a string-family type with patterns, at one
   derivation step or two, under each whiteSpace facet) and types they
   must leave to the string: a length, an enumeration, a number, a date, a
   boolean, a list, a union, an ID.")

(defparameter *octet-settle-values*
  (list "123-AB" "123-XY" "12-AB" "123-ab" " 123-AB" "123-AB " "123&#45;AB" "1&#50;3-XY" "zz-XY"
        "aaa" "bbb" "ab" ""
        "2026-10-09" " 2026-10-09 " "2026-10-09&#10;" "2026-1-09" "2026-10-09  " "&#9;2026-10-09"
        "alpha beta" "alpha  beta" " alpha beta" "alpha beta " "αβγ δεζ" "αβγ&#32;δεζ" "alpha&#9;beta"
        (format nil "alpha~%beta") "abc def" (format nil "abc~cdef" #\Tab)
        "a  b" (format nil "a~cb" #\Tab) "a b" "a&#9;b" " a" "a " "a"
        "ABC" "word" "wordy" "wordiness" "λόγος" "λόγοςλόγος" "w0rd" "red" "blue" "green" " red"
        "42" "07" "7" "99" " 42 " "abc" "a b c" "a:b" "true" "0" "maybe"
        "k1" "k2" "x1" "k 1" "ncname" "nc name" "1nc" "中文" "en-GB" "english-language-x"
        "<![CDATA[123-AB]]>" "123<!--c-->-AB" "12<![CDATA[3-X]]>Y")
  "Lexical forms as a document writes them: valid and not, each shape of
   whitespace, references the scan decodes into another buffer, text past
   ASCII, and content that is more than one text node.")

(defun octet-settle-vocabulary ()
  (let ((vocab (xsd:walk-xsd-tree
                (cl-xml-vocabularies/dom:document-element
                 (cl-xml-vocabularies/dom:parse-xml
                  (coerce *octet-settle-schema* '(simple-array character (*))))))))
    (xsd::finalise-vocabulary vocab)
    vocab))

(defun octet-settle-parse (xml)
  (cl-xml-vocabularies/dom:parse-xml (coerce xml '(simple-array character (*)))))

(defun octet-settle-instance (seed rows)
  "A document of ROWS rows, each attribute and element given one of
   *OCTET-SETTLE-VALUES* by SEED."
  (let ((state (sb-ext:seed-random-state seed)) (keys 0))
    (flet ((pick () (nth (random (length *octet-settle-values*) state) *octet-settle-values*)))
      (with-output-to-string (out)
        (write-string "<root>" out)
        (dotimes (r rows)
          (write-string "<row>" out)
          (dotimes (k (1+ (random 3 state)))
            (write-string "<e" out)
            (dolist (a '("part" "partX" "two" "tok" "toks" "norm" "word" "colour" "num" "num2"
                         "flag" "day" "names" "either" "key" "ref" "nc" "s" "lang" "fix"))
              (when (zerop (random 3 state))
                (let ((value (pick)))
                  ;; markup has no place in an attribute value; and most
                  ;; keys are made distinct, so some IDs are duplicates
                  ;; and most are not
                  (unless (search "<!" value)
                    (when (and (string= a "key") (string= value "k1"))
                      (setf value (format nil "k~d" (incf keys))))
                    (format out " ~a='~a'" a value)))))
            (format out ">~a</e>" (pick)))
          (dolist (e '("part" "tok" "toks" "norm" "word" "num" "key" "nc" "s"
                       "dbl" "tab" "lead" "trail" "num2" "sc"))
            (dotimes (k (random 3 state))
              (format out "<~a>~a</~a>" e (pick) e)))
          (write-string "</row>" out))
        (write-string "</root>" out)))))

(defun octet-settle-ranges (doc)
  "(values given wrong): how many ranges NODE-CONTENT-OCTETS gives over
   DOC's attributes, text nodes and elements, and how many of them are
   not the node's string."
  (let ((given 0) (wrong 0))
    (labels ((look (node text)
               (multiple-value-bind (octets start end)
                   (cl-xml-vocabularies/dom:node-content-octets node)
                 (when octets
                   (incf given)
                   ;; a range that is not text at all does not decode
                   (unless (equal text (ignore-errors
                                        (sb-ext:octets-to-string
                                         octets :start start :end end :external-format :utf-8)))
                     (incf wrong)))))
             (walk (element)
               (dolist (a (cl-xml-vocabularies/dom:attributes element))
                 (look a (cl-xml-vocabularies/dom:string-value a)))
               (look element (xsd::validation-element-text element))
               (dolist (c (cl-xml-vocabularies/dom:child-nodes element))
                 (case (cl-xml-vocabularies/dom:node-type c)
                   (:text (look c (cl-xml-vocabularies/dom:string-value c)))
                   (:element (walk c))))))
      (walk (cl-xml-vocabularies/dom:document-element doc)))
    (values given wrong)))

(defun test-octets-settle ()
  (format t "~%=== a value's verdict asked of its octets ===~%")
  (let ((vocab (octet-settle-vocabulary)))
    (flet ((type-named (local)
             (or (xsd:find-type (xsd:xsd-vocabulary-registry vocab) (xsd:make-qname "" local))
                 (xt local)))
           (violations (xml flag)
             (let ((xsd:*settle-by-octets* flag))
               (multiple-value-list
                (xsd:validate-instance (octet-settle-parse xml) (list vocab) :mode :strict)))))
      ;; 2. which values the octets settle. The string route's verdict
      ;;    beside each: the octets never settle what it refuses.
      (dolist (row '(("part" "123-AB" t t "a pattern on xs:string")
                     ("part" "12-AB" nil nil "the pattern refuses it")
                     ("part" "123&#45;AB" nil t "a reference: the scan decoded it elsewhere")
                     ("part" "<![CDATA[123]]>-AB" nil t "two text nodes")
                     ("partX" "123-XY" t t "patterns at two steps, both matched")
                     ("partX" "123-AB" nil nil "the derived step's pattern refuses it")
                     ("two" "bbb" t t "two patterns at one step: either")
                     ("tok" "2026-10-09" t t "xs:token, already collapsed")
                     ("tok" " 2026-10-09 " nil t "xs:token, to be collapsed first")
                     ("toks" "αβγ δεζ" t t "text past ASCII")
                     ("toks" "alpha  beta" nil t "two spaces, to be collapsed first")
                     ("dbl" "a  b" nil nil "matches as written, not once collapsed")
                     ("dbl" "a&#9;&#9;b" nil nil "two tabs, likewise")
                     ("dbl" "a&#10;&#10;b" nil nil "two newlines, likewise")
                     ("dbl" "a&#13;&#13;b" nil nil "two returns, likewise")
                     ("lead" " a" nil nil "a leading space, likewise")
                     ("trail" "a " nil nil "a trailing space, likewise")
                     ("norm" "abc def" t t "xs:normalizedString, nothing to replace")
                     ("string" "anything at all" t t "xs:string: nothing can refuse it")
                     ("NCName" "ncname" t t "a built-in pattern")
                     ("NCName" "nc name" nil nil "the built-in pattern refuses it")
                     ("word" "word" nil t "a length facet: the string's")
                     ("colour" "red" nil t "an enumeration: the string's")
                     ("num2" "42" nil t "a number: its value is not its lexical form")
                     ("day" "2026-10-09" nil t "a date, likewise")
                     ("boolean" "true" nil t "a boolean, likewise")
                     ("boolean" "maybe" nil nil "and one that is none")
                     ("key" "k1" nil t "an xs:ID: its value is recorded")
                     ("IDREF" "k1" nil t "an xs:IDREF, likewise")
                     ("names" "a b c" nil t "a list")
                     ("either" "42" nil t "a union")))
        (destructuring-bind (type-name written settles valid why) row
          (let* ((element (cl-xml-vocabularies/dom:document-element
                           (octet-settle-parse (format nil "<v>~a</v>" written))))
                 (type (type-named type-name)))
            (check (format nil "~a ~s: the octets ~:[leave it to the string~;settle it~] (~a)"
                           type-name written settles why)
                   (and (xsd::octets-settle-type-p element type) t) settles)
            (check (format nil "~a ~s: the string route ~:[refuses~;accepts~] it" type-name written valid)
                   (and (xsd:validate-value-against-type (xsd::validation-element-text element) type) t)
                   valid))))
      (check "the flag off: nothing is settled by octets"
             (let ((xsd:*settle-by-octets* nil))
               (xsd::octets-settle-type-p
                (cl-xml-vocabularies/dom:document-element (octet-settle-parse "<v>123-AB</v>"))
                (type-named "part")))
             nil)
      ;; 1 and 3, over whole documents
      (let ((given 0) (wrong 0) (found 0) (differ 0))
        (dotimes (seed 120)
          (let ((xml (octet-settle-instance (1+ seed) 12)))
            (multiple-value-bind (g w) (octet-settle-ranges (octet-settle-parse xml))
              (incf given g) (incf wrong w))
            (let ((by-string (violations xml nil)))
              (incf found (length (first by-string)))
              (unless (equal by-string (violations xml t))
                (incf differ)))))
        (check "NODE-CONTENT-OCTETS gives ranges over 120 documents" (> given 40000) t)
        (check "each range it gives is the node's string" wrong 0)
        (check "the documents hold violations to find" (> found 20000) t)
        (check "the same violations by octets as by strings, in all 120" differ 0)))))
