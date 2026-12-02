;;;; fn40-names.lisp — fn:parse-QName (spec:fn-40#func-parse-QName “fn:parse-QName”),
;;;; fn:in-scope-namespaces (spec:fn-40#func-in-scope-namespaces “fn:in-scope-namespaces”) and fn:transitive-closure
;;;; (spec:fn-40#func-transitive-closure “fn:transitive-closure”).
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026. Here in src/eval because fn:parse-QName
;;;; reads the static context's namespaces and fn:transitive-closure calls
;;;; a function item and orders nodes — all three on owners this module has.

(in-package #:cl-xml-vocabularies/eval)

(defun %parse-qname-refuse (value)
  (error "err:FOCA0002 — fn:parse-QName: ~s is not an EQName" value))

(defun %parse-qname-lexical (text value)
  "The xs:QName of TEXT, `in the form prefix:local' or an NCName, by F&O
   4.0 spec:fn-40#func-parse-QName “fn:parse-QName”: an NCName is `a QName in no namespace'; a prefixed name's
   prefix is resolved `using the in-scope namespace bindings from the
   static context', err:FONS0004 when it `cannot be resolved'."
  (let* ((colon (position #\: text))
         (prefix (and colon (subseq text 0 colon)))
         (local (if colon (subseq text (1+ colon)) text)))
    (unless (and (xname:ncname-p local) (or (null prefix) (xname:ncname-p prefix)))
      (%parse-qname-refuse value))
    (if prefix
        (let ((uri (nav:resolve-name-test-prefix prefix nil)))
          (unless (and (stringp uri) (plusp (length uri)))
            (error "err:FONS0004 — fn:parse-QName: no namespace is bound to the prefix ~a" prefix))
          (fn-ns:|QName| uri text))
        (fn-ns:|QName| "" text))))

(defun fn-ns:|parse-QName| (value)
  "fn:parse-QName($value as xs:string?) as xs:QName?  (spec:fn-40#func-parse-QName “fn:parse-QName”)

   `If $value is the empty sequence, the result is the empty sequence.
   Otherwise, leading and trailing whitespace in $value is stripped'. An
   NCName or a lexical QName is read by %PARSE-QNAME-LEXICAL; `Q{uri}local,
   where the uri part may be zero-length, or Q{uri}prefix:local' is
   fn:QName(uri, local) or fn:QName(uri, prefix:local). err:FOCA0002 when
   the value `does not match the XPath production EQName, or if the input
   is a URIQualifiedName in which the namespace prefix is present but the
   namespace URI is absent'."
  (let ((item (if (and (consp value) (null (cdr value))) (car value) value)))
    (when item
      (let* ((text (string-trim '(#\Space #\Tab #\Newline #\Return)
                                (cl-xml-vocabularies/fn::to-xpath-string item)))
             (close (and (>= (length text) 2) (string= "Q{" text :end2 2)
                         (position #\} text))))
        (cond ((not (and (>= (length text) 2) (string= "Q{" text :end2 2)))
               (%parse-qname-lexical text item))
              ((or (null close) (find #\{ text :start 2 :end close))
               (%parse-qname-refuse item))
              (t (let* ((uri (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq text 2 close)))
                        (name (subseq text (1+ close)))
                        (colon (position #\: name)))
                   (unless (and (if colon
                                    (and (xname:ncname-p (subseq name 0 colon))
                                         (xname:ncname-p (subseq name (1+ colon))))
                                    (xname:ncname-p name))
                                (not (and colon (zerop (length uri)))))
                     (%parse-qname-refuse item))
                   (fn-ns:|QName| uri name))))))))

(defun fn-ns:|in-scope-namespaces| (element)
  "fn:in-scope-namespaces($element as element())
   as map((xs:NCName | enum('')), xs:anyURI)  (spec:fn-40#func-in-scope-namespaces “fn:in-scope-namespaces”)

   `one entry for each in-scope namespace: the key of the entry is the
   namespace prefix or a zero-length string, and the corresponding value
   is the namespace URI' — a prefix `as an instance of xs:NCName', the
   default namespace's key `the zero-length string as an instance of
   xs:string'. `The XML namespace is in scope for every element'. The
   bindings are the namespace axis's (NAV:AXIS-NAMESPACE)."
  (let ((item (if (and (consp element) (null (cdr element))) (car element) element)))
    (unless (and item (nav:node-p item) (eq (nav:node-type item) :element))
      (coded-error "err:XPTY0004 — fn:in-scope-namespaces: not one element node: ~s" element))
    (xm:map-from-pairs
     (loop for namespace in (nav:axis-namespace item)
           for prefix = (or (nav:local-name namespace) "")
           collect (cons (if (plusp (length prefix))
                             (xt:make-typed-value :type :ncname :value prefix)
                             "")
                         (xt:make-typed-value :type :anyuri :value (nav:string-value namespace)))))))

(defun fn-ns:|transitive-closure| (node step)
  "fn:transitive-closure($node as node()?, $step as fn($node as node())
   as node()*) as node()*  (spec:fn-40#func-transitive-closure “fn:transitive-closure”)

   `the set of GNodes that are reachable from $node by applying the $step
   function one or more times … always … in document order with no
   duplicates'; `If $node is an empty sequence, the function returns the
   empty sequence.' The draft's tc-inclusive, iterated: the new nodes of
   each round are stepped from until a round finds none.

   `The function works with both XNodes and JNodes' (J5, 2026-10-15): the
   two doors ask NAV:GNODE-P; a JNode's identity is EQ, so the SEEN table
   is the set the draft's `except' and `union' make, and
   NAV:SORT-INTO-DOCUMENT-ORDER orders JNodes by their tree's order key."
  (let ((start (if (and (consp node) (null (cdr node))) (car node) node))
        (step (cl-xml-vocabularies/fn:coerce-to-xpath-function step 1))
        (seen (make-hash-table :test 'eq))
        (found '()))
    (when start
      (unless (nav:gnode-p start)
        (coded-error "err:XPTY0004 — fn:transitive-closure: not a node: ~s" node))
      (loop with frontier = (list start)
            while frontier
            do (let ((next '()))
                 (dolist (from frontier)
                   (let ((reached (funcall step from)))
                     (dolist (n (if (listp reached) reached (list reached)))
                       (unless (nav:gnode-p n)
                         (coded-error "err:XPTY0004 — fn:transitive-closure: the step function returned ~s, not a node" n))
                       (unless (gethash n seen)
                         (setf (gethash n seen) t)
                         (push n next)
                         (push n found)))))
                 (setf frontier next)))
      (nav:sort-into-document-order found))))
