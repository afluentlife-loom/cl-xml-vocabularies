;;;; src/relaxng/datatypes.lisp — datatype libraries.
;;;;
;;;; RELAX NG §6.2.8-6.2.9 leave datatypes to LIBRARIES: the empty URI is
;;;; RELAX NG's built-in library (string, token — §6.2.8's "the built-in
;;;; datatype library"), and "http://www.w3.org/2001/XMLSchema-datatypes" is
;;;; W3C XML Schema's (specs/relaxng-xsd-20010907.xml). The XSD library is
;;;; answered by THIS ENGINE's XPath — castable-as and eq over xs: types —
;;;; so there is one implementation of XSD datatypes in the project, not two.

(in-package #:cl-xml-vocabularies/relaxng)

(defstruct (dt (:constructor make-dt (library name allows equal)))
  library name
  allows    ; (value params context) -> boolean
  equal)    ; (v1 cx1 v2 cx2) -> boolean

(defparameter +xsd-library+ "http://www.w3.org/2001/XMLSchema-datatypes")

(defun normalize-ws (s)
  (format nil "~{~a~^ ~}" (split-whitespace s)))

(defparameter *builtin*
  (list (make-dt "" "string" (lambda (v p cx) (declare (ignore v p cx)) t)
                 (lambda (a cxa b cxb) (declare (ignore cxa cxb)) (string= a b)))
        (make-dt "" "token" (lambda (v p cx) (declare (ignore v p cx)) t)
                 (lambda (a cxa b cxb) (declare (ignore cxa cxb))
                   (string= (normalize-ws a) (normalize-ws b)))))
  "RELAX NG §6.2.8's built-in library: string compares by identity, token
   after whitespace normalization; neither takes parameters.")

;;; --- XSD through the engine -------------------------------------------------

(defun %xpath (expr)
  ;; called directly: this system depends on /xpath, so the evaluator loads
  ;; first (internal record of 2026-12-04, decision of 2026-12-04; until then looked up by name)
  (cl-xml-vocabularies/eval:evaluate-xpath expr))

(defun %lit (s)
  "S as an XPath string literal."
  (format nil "'~a'" (with-output-to-string (o)
                       (loop for c across s do (if (char= c #\') (write-string "''" o) (write-char c o))))))

(defun %truthy (v)
  (let ((x (if (consp v) (first v) v)))
    (and x (not (eq x :false)) (not (equal (princ-to-string x) "false")))))

(defun %castable (value type)
  (handler-case (%truthy (%xpath (format nil "~a castable as xs:~a" (%lit value) type)))
    (error () nil)))

(defun %xsd-equal (type a b)
  (handler-case (%truthy (%xpath (format nil "xs:~a(~a) eq xs:~a(~a)" type (%lit a) type (%lit b))))
    (error () nil)))

(defparameter *xsd-types*
  '("string" "normalizedString" "token" "language" "Name" "NCName" "NMTOKEN" "NMTOKENS"
    "ID" "IDREF" "IDREFS" "ENTITY" "ENTITIES" "QName" "NOTATION" "anyURI" "boolean"
    "decimal" "integer" "nonPositiveInteger" "negativeInteger" "long" "int" "short" "byte"
    "nonNegativeInteger" "unsignedLong" "unsignedInt" "unsignedShort" "unsignedByte"
    "positiveInteger" "float" "double" "duration" "dateTime" "time" "date" "gYearMonth"
    "gYear" "gMonthDay" "gDay" "gMonth" "hexBinary" "base64Binary")
  "The XSD built-in datatypes the XSD library exposes (RELAX NG XSD Datatypes
   §2): all but anySimpleType.")

;;; QName (and NOTATION) are context-dependent: a prefix resolves in the
;;; namespace context of WHERE the value is written — the schema's value
;;; element (whose default is its ns attribute, §4.9) or the instance element
;;; (whose default is its in-scope default namespace). CX is (NODE . DEFAULT)
;;; for a schema value and the instance element node otherwise.

(defun %cx-resolve (prefix cx)
  (let ((node (if (consp cx) (car cx) cx)))
    (cond ((string= prefix "xml") "http://www.w3.org/XML/1998/namespace")
          ((string= prefix "") (if (consp cx) (cdr cx)
                                   (or (and node (nav:namespace-uri-for-prefix node "")) "")))
          (t (and node (nav:namespace-uri-for-prefix node prefix))))))

(defun %qname (s cx)
  "(NS . LOCAL) of the QName S in CX, or NIL when it is not one or its
   prefix is unbound."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) s))
         (colon (position #\: s))
         (prefix (if colon (subseq s 0 colon) ""))
         (local (if colon (subseq s (1+ colon)) s)))
    (when (and (plusp (length local)) (not (find #\: local)) (not (find #\Space local))
               (or (null colon) (plusp colon)))
      (let ((ns (%cx-resolve prefix cx)))
        (and ns (cons ns local))))))

(defun %facets-ok (value params type)
  "XSD facets (RELAX NG XSD Datatypes §2): each PARAM against VALUE, by the
   engine's XPath over the typed value where the facet is on the value
   space, over the lexical form where it is on the lexical space (pattern)."
  (every (lambda (p)
           (destructuring-bind (facet . arg) p
             (handler-case
                 (%truthy
                  (%xpath
                   (cond
                     ((member facet '("length" "minLength" "maxLength") :test #'string=)
                      (let ((len (if (member type '("hexBinary") :test #'string=)
                                     (format nil "(string-length(~a) idiv 2)" (%lit (string-trim " " value)))
                                     (if (member type '("NMTOKENS" "IDREFS" "ENTITIES") :test #'string=)
                                         (format nil "count(tokenize(normalize-space(~a), ' '))" (%lit value))
                                         (format nil "string-length(string(xs:~a(~a)))" type (%lit value))))))
                        (format nil "~a ~a ~a" len
                                (cond ((string= facet "length") "=") ((string= facet "minLength") ">=") (t "<="))
                                (string-trim " " arg))))
                     ((string= facet "pattern")
                      (format nil "matches(~a, ~a)" (%lit value) (%lit (format nil "^(?:~a)$" arg))))
                     ((member facet '("minInclusive" "maxInclusive" "minExclusive" "maxExclusive") :test #'string=)
                      (format nil "xs:~a(~a) ~a xs:~a(~a)" type (%lit value)
                              (cond ((string= facet "minInclusive") "ge") ((string= facet "maxInclusive") "le")
                                    ((string= facet "minExclusive") "gt") (t "lt"))
                              type (%lit arg)))
                     ((string= facet "totalDigits")
                      (format nil "string-length(replace(string(abs(xs:decimal(~a))), '[^0-9]|^0+|\\.0*$', '')) le ~a"
                              (%lit value) (string-trim " " arg)))
                     ((string= facet "fractionDigits")
                      (format nil "string-length(substring-after(string(xs:decimal(~a)), '.')) le ~a"
                              (%lit value) (string-trim " " arg)))
                     (t "true()"))))
               (error () nil))))
         params))

(defun xsd-dt (name)
  (cond
    ((not (member name *xsd-types* :test #'string=)) nil)
    ((member name '("QName" "NOTATION") :test #'string=)
     (make-dt +xsd-library+ name
              (lambda (v params cx) (and (%qname v cx) (%facets-ok v params "string")))
              (lambda (a cxa b cxb) (let ((x (%qname a cxa)) (y (%qname b cxb))) (and x y (equal x y))))))
    (t (make-dt +xsd-library+ name
                (lambda (v params cx) (declare (ignore cx)) (and (%castable v name) (%facets-ok v params name)))
                (lambda (a cxa b cxb) (declare (ignore cxa cxb)) (%xsd-equal name a b))))))

(defun find-datatype (library name)
  "The datatype NAME of LIBRARY, or NIL when the library or the type is not
   supported (RELAX NG §4.16/§7: an incorrect schema)."
  (cond ((string= library "") (find name *builtin* :key #'dt-name :test #'string=))
        ((string= library +xsd-library+) (xsd-dt name))))
