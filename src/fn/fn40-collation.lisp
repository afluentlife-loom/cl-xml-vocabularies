;;;; fn40-collation.lisp — F&O 4.0's fn:collation
;;;; (spec:fn-40#func-collation) and fn:collation-available
;;;; (spec:fn-40#func-collation-available).
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 11 November 2026 (internal record of 2026-11-15; fn:collation's keys brought to it
;;;; by internal record of 2026-11-23). Both functions sit on the collation
;;;; layer's one resolver, COLLATION:RESOLVE-COLLATION: fn:collation only
;;;; writes a URI, and fn:collation-available asks the resolver whether it
;;;; takes one.

(in-package #:cl-xml-vocabularies/fn)

(defparameter +uca-collation-uri+ "http://www.w3.org/2013/collation/UCA"
  "spec:fn-40#func-collation (implements) “the scheme and path http://www.w3.org/2013/collation/UCA”.")

(defun %collation-parameter (key value)
  "The `keyword=value' of one entry of fn:collation's options,
   spec:fn-40#func-collation (implements) “the keyword is the same as the string value of the key in the map, and the value is the string value of the corresponding value, except where the value is of type xs:boolean, in which case true and false are translated to yes and no”.
   err:XPTY0004 for an entry `whose
   key is not of type xs:string, xs:anyURI, or xs:untypedAtomic, or whose
   corresponding value is not castable to xs:string'."
  (let ((name (xt:unwrap key))
        (item (if (and (consp value) (null (cdr value))) (car value) value)))
    (unless (and (stringp name)
                 (or (stringp key)
                     (and (xt:typed-value-p key)
                          (member (xt:tv-type key) '(:string :anyuri :untypedatomic)))))
      (coded-error "err:XPTY0004 — fn:collation: the option key ~s is not a string, a URI or untyped" key))
    (when (or (null item) (consp item) (xm:xdm-map-p item)
              (and (vectorp item) (not (stringp item)))
              (xpath-function-item-p item)
              (cl-xml-vocabularies/dom:node-p item))
      (coded-error "err:XPTY0004 — fn:collation: the value of the option ~a is not castable to xs:string: ~s"
             name value))
    (format nil "~a=~a" name
            (cond ((eq item (xt:xpath-bool t)) "yes")
                  ((eq item (xt:xpath-bool nil)) "no")
                  (t (to-xpath-string item))))))

(defun fn:|collation| (options)
  "fn:collation($options as map(*)) as xs:string  spec:fn-40#func-collation (implements)

   `a string in the form of a URI with the scheme and path
   http://www.w3.org/2013/collation/UCA followed by an optional query
   part. The query part is absent if options is empty. Otherwise it
   consists of a question mark followed by a sequence of one or more
   semicolon-separated parameters', one for each entry, in the map's
   order. `The function does not check whether the implementation
   actually recognizes the resulting collation URI', and no default is
   written into it.

   EVERY KEY AS GIVEN. The tracked draft (since internal record of 2026-11-15) exempts this
   function from the undescribed-key refusal: `The option parameter
   conventions apply, except as regards the handling of options not
   defined in this specification. Specifically: If the option key is of
   type xs:string, xs:anyURI, or xs:untypedAtomic then it is converted to a
   string, and produces a URI query parameter which is handled as
   described in' the UCA section — where an unrecognized keyword is refused
   under fallback=no and ignored otherwise (COLLATION:PARSE-COLLATION-URI).
   So `keyword', `hiragana-quaternary' and the corpus's `case-first' are
   written as they are given (QT4 fn-collation-UCA-002, -011, -018, -802;
   internal record of 2026-11-23). Until internal record of 2026-11-23 the map went through %OPTIONS-MAP-40, which
   refused a key the table does not name (XPTY0004) and rewrote case-first,
   case-level and max-variable as caseFirst, caseLevel and maxVariable (X45a,
   under the draft of 15 September 2026). A key of any other type is
   XPTY0004 (%COLLATION-PARAMETER)."
  (let ((map (if (and (consp options) (null (cdr options))) (car options) options))
        (parameters '()))
    (unless (xm:xdm-map-p map)
      (coded-error "err:XPTY0004 — fn:collation: the options are not a map: ~s" options))
    (xm:do-map (key value map)
      (push (%collation-parameter key value) parameters))
    (format nil "~a~@[?~{~a~^;~}~]" +uca-collation-uri+ (reverse parameters))))

(defun fn:|collation-available| (collation)
  "fn:collation-available($collation as xs:string) as xs:boolean
   spec:fn-40#func-collation-available (implements) “The function returns true if and only if the implementation recognizes the candidate collation URI”:
   asked of the one resolver
   every $collation argument goes through, whose refusal is FOCH0002."
  (let ((uri (xt:unwrap (if (and (consp collation) (null (cdr collation))) (car collation) collation))))
    (unless (stringp uri)
      (coded-error "err:XPTY0004 — fn:collation-available: the collation is not a string: ~s" collation))
    (xt:xpath-bool
     (handler-case (progn (cl-xml-vocabularies/collation:resolve-collation uri) t)
       (error () nil)))))
