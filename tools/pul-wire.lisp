;;;; tools/pul-wire.lisp — a pending update list as data: its writer, its
;;;; reader, and the export of internal record of 2026-11-21's spike cases.
;;;;
;;;; WHY THIS SHAPE (internal record of 2026-11-21, decisions of 2026-11-15(b) and 713)
;;;;
;;;; The engine's list (XQ::UPDATE-PRIMITIVE, src/xquery-update/pul.lisp)
;;;; cannot leave the image: its targets are live node handles and its
;;;; content live copies. Decision of 2026-11-21 fixes what a list must carry to
;;;; travel — internal record of 2026-11-21's R2: each primitive its KIND, its TARGET as an
;;;; address into the tree AS IT WAS BEFORE ANY PRIMITIVE APPLIED (XQUF 3.0
;;;; §2.5: every target is the snapshot's), its CONTENT as XDM, its VALUE
;;;; and its position in EVALUATION ORDER (upd:mergeUpdates, XQUF 3.0
;;;; §8.2.2); the list its inherit-namespaces, its revalidation mode and the
;;;; IDENTITY OF THE BASE it was computed against. The receiver runs the
;;;; checks itself (upd:compatibilityCheck, XQUF 3.0 §8.2.3) and never
;;;; trusts the sender's.
;;;;
;;;; This is a TOOL beside the engine, not src/: the writer captures the
;;;; list the engine itself collects, by encapsulating XQ::APPLY-UPDATES for
;;;; the extent of one evaluation (the arguments read before the call goes
;;;; through, so every address is into the pre-update tree); the reader
;;;; decodes a list against the receiver's own base and applies it by
;;;; XQ::APPLY-UPDATES, whose :CHECK T is the receiver's re-check. So no
;;;; band can move by it.
;;;;
;;;; THE FORM (version 2, internal record of 2026-11-21; the Rust port's crates/xpath-ir
;;;; src/pul.rs reads the same, behind its `xquf' feature). Compact JSON, as
;;;; the port's json::Json writes it, so a list re-encodes byte for byte:
;;;;   {"format":"xquf-pul","version":2,"inherit-namespaces":B,
;;;;    "revalidation":"skip","insert-into":"last","bases":[BASE…],
;;;;    "primitives":[P…]}
;;;;   BASE {"id":N,"kind":S,"sha256":HEX,"source":I|null,"tree":NODE|null}
;;;;     — SOURCE an index into the sources the receiver holds itself (a
;;;;     case's mutable sources), whose state it carries from list to list;
;;;;     any other base (a copy, XQUF 3.0 §5.6; a constructed node; a put's
;;;;     node) carries its TREE, which the receiver rebuilds
;;;;   P    {"order":N,"kind":K,"target":ADDRESS,"content":[NODE…],"value":V,
;;;;         "params":S|null}
;;;;   ADDRESS {"base":N,"path":[I…],"attribute":NAME|null,"node-kind":S}
;;;;     — I a child position (0-based, every child kind counted) from the
;;;;     base's root; NAME the attribute's name when the target is one with
;;;;     an owner element (a base's root, a copied attribute, is the empty
;;;;     path)
;;;;   NAME {"prefix":S,"local":S,"uri":S}
;;;;   NODE the canonical XDM form (NODE-JSON): kind, name, type, an
;;;;     element's nilled, is-id and is-idrefs and an attribute's is-id and
;;;;     is-idrefs, in-scope namespaces (sorted, xml left out), attributes
;;;;     (sorted by URI then local name), children, value — the form a
;;;;     result tree is compared in, and SHA-256 of a base's form is its
;;;;     identity.
;;;; REVALIDATION is XQUF 3.0 §3.1's mode the list was applied in: the mode
;;;; of the module that made it (XQUF 3.0 §2.5 a main module's snapshot,
;;;; XQUF 3.0 §5.6 a copy modify's module), so a list a library module's
;;;; copy modify made carries the library's — the export's mode PER LIST,
;;;; which a receiver's host hands APPLY-PUL to check (decision of 2026-11-24,
;;;; internal record of 2026-11-24).
;;;; K is XQUF 3.0 §8.1's primitive name (insertInto, rename, …); V the
;;;; rename's NAME, replaceValue's string, a put's resolved URI, else null;
;;;; PARAMS a put's $params as their adaptive serialization (an XQuery
;;;; expression that reads back as them). insertInto puts its nodes LAST, as
;;;; XQ::APPLY-PRIMITIVE does: XQUF 3.0 §8.1.3 leaves the positions
;;;; `implementation-dependent', so the form states the engine's. Version 1
;;;; (internal record of 2026-11-21's spike, internal record of 2026-11-21) is
;;;; version 2 less the typed properties, the bases' source and tree, the
;;;; params and the insertInto statement; APPLY-PUL reads both.
;;;;
;;;; A list's AFTER (CAPTURE-PUL) is {"error":CODE|null,"trees":[NODE…],
;;;; "puts":[TEXT…]}: what XQ::APPLY-UPDATES raised, its bases' trees once
;;;; it returned (as they were when it raised: internal record of 2026-11-21's atomicity) and
;;;; the texts its puts stored, in order; "scraped":true after "puts" when
;;;; CODE is ERROR-CODE's scrape of a condition that carries no code, not
;;;; the engine's code (internal record of 2026-11-26). The export of every update case
;;;; (tools/emit-qt3-cases.lisp EXPORT-XQUF-CASES, internal record of 2026-11-21) carries each
;;;; row's lists as `updates' and their AFTERs as `after'; RECEIVE-UPDATES
;;;; is the CL receiver held to one row.
;;;;
;;;; USAGE (a cold image with the engine and cl-xml-vocabularies/xquery-update):
;;;;   (load "tools/pul-wire.lisp")
;;;;   (pul-wire:check-spike #p"internal record of 2026-11-21")

(defpackage #:pul-wire
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:xq #:cl-xml-vocabularies/xquery)
                    (#:eval #:cl-xml-vocabularies/eval)
                    ;; ERROR-CODE's reader: /xslt, which /xquery depends on
                    ;; (internal record of 2026-11-25)
                    (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:node-json #:capture-pul #:capture-cells #:pul-json #:read-json #:write-json
           #:json-text #:jget #:tree-digest #:rebuild #:apply-pul #:receive-updates #:revalidate-owed
           #:*put-uri-rewrite* #:export-spike #:check-spike))

(in-package #:pul-wire)

(defun write-json (value out)
  "VALUE, in the JSON model, to the stream OUT: (:obj (KEY . VALUE) ...)
   with its keys in the order written, (:arr VALUE ...), a string, an
   integer, (:num TEXT) a number READ-JSON kept as its text, :true, :false
   or :null — the port's json::Json, written compact and escaped as its
   json::write_string escapes, so a value written here reads there and
   re-encodes unchanged."
  (labels ((str (s)
             (write-char #\" out)
             (loop for ch across s
                   do (case ch
                        (#\" (write-string "\\\"" out))
                        (#\\ (write-string "\\\\" out))
                        (#\Newline (write-string "\\n" out))
                        (#\Return (write-string "\\r" out))
                        (#\Tab (write-string "\\t" out))
                        (t (if (< (char-code ch) 32)
                               (format out "\\u~:@(~4,'0x~)" (char-code ch))
                               (write-char ch out)))))
             (write-char #\" out)))
    (cond ((stringp value) (str value))
          ((integerp value) (format out "~d" value))
          ((eq value :true) (write-string "true" out))
          ((eq value :false) (write-string "false" out))
          ((eq value :null) (write-string "null" out))
          ((and (consp value) (eq (first value) :num)) (write-string (second value) out))
          ((and (consp value) (eq (first value) :arr))
           (write-char #\[ out)
           (loop for (v . more) on (rest value)
                 do (write-json v out) (when more (write-char #\, out)))
           (write-char #\] out))
          ((and (consp value) (eq (first value) :obj))
           (write-char #\{ out)
           (loop for ((k . v) . more) on (rest value)
                 do (str k) (write-char #\: out) (write-json v out)
                    (when more (write-char #\, out)))
           (write-char #\} out))
          (t (error "pul-wire: no JSON form for ~s" value)))))

(defun json-text (value)
  (with-output-to-string (out) (write-json value out)))

(defun read-json (text)
  "TEXT, one JSON value, into the JSON model WRITE-JSON writes. Numbers
   are integers only: the form has no other."
  (let ((i 0) (n (length text)))
    (labels ((ws () (loop while (and (< i n) (member (char text i) '(#\Space #\Tab #\Newline #\Return)))
                          do (incf i)))
             (expect (ch)
               (ws)
               (unless (and (< i n) (char= (char text i) ch))
                 (error "pul-wire: ~a expected at ~d" ch i))
               (incf i))
             (word (w v)
               (unless (and (<= (+ i (length w)) n) (string= w text :start2 i :end2 (+ i (length w))))
                 (error "pul-wire: ~a expected at ~d" w i))
               (incf i (length w))
               v)
             (str ()
               (expect #\")
               (with-output-to-string (out)
                 (loop for ch = (char text i)
                       do (incf i)
                          (cond ((char= ch #\") (return))
                                ((char= ch #\\)
                                 (let ((e (char text i)))
                                   (incf i)
                                   (case e
                                     (#\n (write-char #\Newline out))
                                     (#\r (write-char #\Return out))
                                     (#\t (write-char #\Tab out))
                                     (#\u (write-char (code-char (parse-integer text :start i :end (+ i 4) :radix 16)) out)
                                      (incf i 4))
                                     (t (write-char e out)))))
                                (t (write-char ch out))))))
             (value ()
               (ws)
               (case (char text i)
                 (#\" (str))
                 (#\{ (incf i)
                  (ws)
                  (if (char= (char text i) #\})
                      (progn (incf i) (list :obj))
                      (cons :obj (loop collect (let ((k (str))) (expect #\:) (cons k (value)))
                                       do (ws)
                                       while (char= (char text i) #\,)
                                       do (incf i)
                                       finally (expect #\})))))
                 (#\[ (incf i)
                  (ws)
                  (if (char= (char text i) #\])
                      (progn (incf i) (list :arr))
                      (cons :arr (loop collect (value)
                                       do (ws)
                                       while (char= (char text i) #\,)
                                       do (incf i)
                                       finally (expect #\])))))
                 (#\t (word "true" :true))
                 (#\f (word "false" :false))
                 (#\n (word "null" :null))
                 (t (let ((start i))
                      (loop while (and (< i n) (find (char text i) "-+.eE0123456789")) do (incf i))
                      (when (= start i) (error "pul-wire: a value expected at ~d" i))
                      (handler-case (parse-integer text :start start :end i)
                        (error () (list :num (subseq text start i)))))))))
      (prog1 (value) (ws) (unless (= i n) (error "pul-wire: text after the value at ~d" i))))))

(defun name-json (prefix local uri)
  (list :obj (cons "prefix" (or prefix "")) (cons "local" local) (cons "uri" (or uri ""))))

(defun node-name-json (node)
  "NODE's name as (prefix, local, URI): the prefix read from its
   qualified name, the URI its namespace's registration (DOM:NAMESPACE-URI)."
  (let* ((qname (dom:qualified-name node))
         (colon (position #\: qname)))
    (name-json (if colon (subseq qname 0 colon) "") (dom:local-name node) (dom:namespace-uri node))))

(defun type-json (node)
  "NODE's type annotation as an EQName, Q{uri}local; null for a kind that
   has none."
  (let ((type (ignore-errors (dom:type-annotation node))))
    (if (consp type)
        (format nil "Q{~a}~a" (car type) (cdr type))
        :null)))

(defvar *form-version* 2
  "The version of the form NODE-JSON writes, so of every digest: 2, or 1
   — internal record of 2026-11-21's spike, whose canonical form has no typed properties —
   which APPLY-PUL binds for a version 1 list and CHECK-SPIKE for the
   spike's file.")

(defun typed-properties (node)
  "NODE's typed properties beside its type, as the form's members: an
   element's nilled, is-id and is-idrefs (XDM 3.1 §6.2.1), an attribute's
   is-id and is-idrefs (XDM 3.1 §6.3.1), each true or false. The id kind
   is the engine's one judgment (FN:*ATTRIBUTE-ID-KIND-FN*: the node's mark,
   else its annotation's); nilled is fn:nilled's. Version 1 carried none,
   so a DTD-declared ID and a plain attribute were one digest (internal record of 2026-11-21
   S1, K2); under *FORM-VERSION* 1 there are none still."
  (if (< *form-version* 2)
      '()
      (let ((id-kind (ignore-errors (funcall cl-xml-vocabularies/fn:*attribute-id-kind-fn* node))))
        (append (when (eq (dom:node-type node) :element)
                  (list (cons "nilled"
                              (if (eq (ignore-errors (funcall (find-symbol "nilled" "com.afluentlife.fn") node))
                                      (cl-xml-vocabularies/types:xpath-bool t))
                                  :true
                                  :false))))
                (list (cons "is-id" (if (eq id-kind :id) :true :false))
                      (cons "is-idrefs" (if (eq id-kind :idref) :true :false)))))))

(defun node-json (node)
  "NODE in the canonical XDM form: what a primitive's content travels as,
   what a result tree is compared in, and what a base's SHA-256 is taken
   of. An element carries its in-scope namespaces (XDM 3.1 §6.2; xml left
   out), sorted by prefix, and its attributes sorted by URI then local
   name, so two trees with the same XDM properties have the same text
   whatever order a parser or an edit left them in; an element and an
   attribute their typed properties (TYPED-PROPERTIES) after their type."
  (ecase (dom:node-type node)
    (:document
     (list :obj (cons "kind" "document")
           (cons "children" (cons :arr (mapcar #'node-json (dom:child-nodes node))))))
    (:element
     (list* :obj (cons "kind" "element")
            (cons "name" (node-name-json node))
            (cons "type" (type-json node))
            (append
             (typed-properties node)
             (list
              (cons "namespaces"
                    (cons :arr (loop for (prefix . uri)
                                       in (sort (copy-list (dom:in-scope-namespace-bindings node))
                                                #'string< :key (lambda (b) (or (car b) "")))
                                     collect (list :obj (cons "prefix" (or prefix "")) (cons "uri" uri)))))
              (cons "attributes"
                    (cons :arr (mapcar #'node-json
                                       (sort (copy-list (dom:attributes node))
                                             (lambda (a b)
                                               (let ((ua (or (dom:namespace-uri a) "")) (ub (or (dom:namespace-uri b) "")))
                                                 (or (string< ua ub)
                                                     (and (string= ua ub) (string< (dom:local-name a) (dom:local-name b))))))))))
              (cons "children" (cons :arr (mapcar #'node-json (dom:child-nodes node))))))))
    (:attribute
     (list* :obj (cons "kind" "attribute") (cons "name" (node-name-json node))
            (cons "type" (type-json node))
            (append (typed-properties node)
                    (list (cons "value" (dom:string-value node))))))
    (:text (list :obj (cons "kind" "text") (cons "value" (dom:string-value node))))
    (:comment (list :obj (cons "kind" "comment") (cons "value" (dom:string-value node))))
    (:processing-instruction
     (list :obj (cons "kind" "processing-instruction") (cons "target" (dom:local-name node))
           (cons "value" (dom:string-value node))))))

(defun tree-digest (root)
  "The identity of a base: SHA-256 (hex) of ROOT's canonical form, UTF-8."
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence :sha256 (sb-ext:string-to-octets (json-text (node-json root))
                                                              :external-format :utf-8))))

(defparameter +kind-names+
  '((:insert-into . "insertInto") (:insert-into-as-first . "insertIntoAsFirst")
    (:insert-into-as-last . "insertIntoAsLast") (:insert-before . "insertBefore")
    (:insert-after . "insertAfter") (:insert-attributes . "insertAttributes")
    (:delete . "delete") (:replace-node . "replaceNode") (:replace-value . "replaceValue")
    (:replace-element-content . "replaceElementContent") (:rename . "rename") (:put . "put"))
  "XQ::UPDATE-PRIMITIVE's kinds and the names XQUF 3.0 §8.1 gives the
   primitives (upd:insertInto …), which the form writes.")

(defun child-path (node)
  "The child positions from NODE's root down to NODE (0-based, every child
   kind counted); NIL for the root itself."
  (loop for n = node then parent
        for parent = (dom:parent-node n)
        while parent
        collect (position n (dom:child-nodes parent)) into steps
        finally (return (reverse steps))))

(defun address-json (node roots)
  "NODE's address in the tree before any primitive applied: the index of
   its root in ROOTS (the list's bases), the child path to it — to its
   owner element for an attribute that has one, whose name follows — and
   its kind. A node that is its base's root is the empty path: a copy
   modify's copy of an attribute is a parentless attribute (XQUF 3.0 §5.6;
   QT4 upd/TransformExpressions.xml id-transform-expr-035), which version
   1 had no address for (internal record of 2026-11-21 S1)."
  (let* ((attribute-p (and (eq (dom:node-type node) :attribute) (dom:parent-node node)))
         (holder (if attribute-p (dom:parent-node node) node)))
    (list :obj
          (cons "base" (position (dom:root node) roots))
          (cons "path" (cons :arr (child-path holder)))
          (cons "attribute" (if attribute-p (node-name-json node) :null))
          (cons "node-kind" (string-downcase (dom:node-type node))))))

(defvar *put-uri-rewrite* #'identity
  "A function of a put's resolved URI answering what the form writes:
   the export (EXPORT-XQUF-CASES) writes a corpus sandpit's URI against
   its virtual root, so the file does not name the host it was made on.")

(defun base-json (root id sources)
  "The list's base ID, ROOT: its kind and SHA-256, and either its index in
   SOURCES, the roots the receiver holds itself, or its TREE (a copy's,
   XQUF 3.0 §5.6; a constructed node's), which a receiver rebuilds
   (REBUILD). Version 1 carried no tree, so a receiver rebuilt a copy
   from the input and refused its own engine's list where the copy is
   not the input's (copy-namespaces no-preserve: internal record of 2026-11-21 S1, K1)."
  (let ((source (position root sources)))
    (list :obj
          (cons "id" id)
          (cons "kind" (string-downcase (dom:node-type root)))
          (cons "sha256" (tree-digest root))
          (cons "source" (or source :null))
          (cons "tree" (if source :null (node-json root))))))

(defun params-json (params)
  "A put's $params (XQUF 3.0 §6.1: an output:serialization-parameters
   element or a map; internal record of 2026-11-21 put them on the primitive) as their
   adaptive serialization, which an XQuery reader reads back as the same
   value (PARAMS-VALUE) — so with no XML declaration, which an element's
   would otherwise begin with; null for none."
  (let ((item (if (and (listp params) (null (rest params))) (first params) params)))
    (if (null item)
        :null
        (let ((text (xq:evaluate-xquery "serialize(., map { 'method': 'adaptive', 'omit-xml-declaration': true() })"
                                        :environment (eval::make-environment :context-item item))))
          (cl-xml-vocabularies/types:unwrap (if (listp text) (first text) text))))))

(defun pul-json (primitives &key (inherit-namespaces t) (revalidation "skip") sources)
  "PRIMITIVES (XQ::UPDATE-PRIMITIVE, in evaluation order, none yet
   applied) as the list's form, version 2, with the bases their targets
   are in, and the bases' roots as a second value. SOURCES are the roots
   the receiver holds itself (a case's mutable sources): a base among them
   names its index, any other carries its tree (BASE-JSON). A put (XQUF
   3.0 §8.1.12) is a primitive like the others: its node a base's —
   carried as a tree when no edit's base holds it — its value the resolved
   URI (through *PUT-URI-REWRITE*) and its params the serialization
   parameters (PARAMS-JSON). The list states that insertInto puts its
   nodes last, as XQ::APPLY-PRIMITIVE does (XQUF 3.0 §8.1.3 leaves the
   positions `implementation-dependent')."
  (let ((roots (remove-duplicates (mapcar (lambda (p) (dom:root (xq::up-target p))) primitives)
                                  :from-end t)))
    (values
     (list :obj
           (cons "format" "xquf-pul")
           (cons "version" 2)
           (cons "inherit-namespaces" (if inherit-namespaces :true :false))
           (cons "revalidation" revalidation)
           (cons "insert-into" "last")
           (cons "bases" (cons :arr (loop for root in roots
                                          for id from 0
                                          collect (base-json root id sources))))
           (cons "primitives"
                 (cons :arr
                       (loop for p in primitives
                             for order from 0
                             for kind = (xq::up-kind p)
                             collect (list :obj
                                           (cons "order" order)
                                           (cons "kind" (cdr (assoc kind +kind-names+)))
                                           (cons "target" (address-json (xq::up-target p) roots))
                                           (cons "content" (cons :arr (if (eq kind :put)
                                                                          '()
                                                                          (mapcar #'node-json (xq::up-content p)))))
                                           (cons "value" (let ((v (xq::up-value p)))
                                                           (case kind
                                                             (:rename (destructuring-bind (prefix local uri) v
                                                                        (name-json prefix local uri)))
                                                             (:replace-value (or v ""))
                                                             (:put (funcall *put-uri-rewrite* v))
                                                             (t :null))))
                                           (cons "params" (if (eq kind :put)
                                                              (params-json (xq::up-content p))
                                                              :null)))))))
     roots)))

(defvar *stored-puts* nil
  "While one list is applied under CAPTURE-PUL or RECEIVE-UPDATES, a cell
   whose CAR collects the texts its puts store, in order, as
   XQ::WRITE-PUT-TEXTS is handed them.")

(defun error-code (condition)
  "CONDITION's error code (\"XUDY0015\"), as the QT3 driver reads one:
   XSLT:ERROR-CODE-NAME, the engine's, which QT3-RAISED-CODE calls — its
   namespace kept, the local part in the standard error namespace, else
   Q{uri}local (Q{}local in none). Since internal record of 2026-11-25 (decision of 2026-11-25) the reader
   is the engine's, not a find-symbol into the test package (internal record of 2026-11-25 F4).

   Called BARE (internal record of 2026-11-26, decision of 2026-11-25): a failure of the reader — unbound,
   a bug — is raised here, never answered by the message scrape, which
   answered every code a message spells with the reader gone (internal record of 2026-11-25
   F3). The scrape is kept for a condition that carries NO code at all —
   none of the engine's channels reads one (XSLT:ERROR-CODE-QNAME without
   its fallback answers NIL) — and answers the first code-shaped token its
   message names, failing that its message, with T as a second value: the
   MARK that the answer is scraped, not the engine's code. CAPTURE-PUL's
   AFTER writes it `scraped': true (AFTER-JSON), CAPTURE-CELLS' cell
   :SCRAPED T, the export's pin-cell row `scraped': true; an answer without
   it is the engine's code."
  (if (xslt:error-code-qname condition nil)
      (xslt:error-code-name condition)
      (let ((message (substitute #\Space #\Newline (princ-to-string condition))))
        (values (or (loop for i from 0 to (- (length message) 8)
                          when (and (every #'upper-case-p (subseq message i (+ i 4)))
                                    (every #'digit-char-p (subseq message (+ i 4) (+ i 8))))
                            return (subseq message i (+ i 8)))
                    message)
                t))))

(defun grant-json (grant)
  "GRANT, a value of DOM:*TRUST-EXPATH-FILE* (fn:put's write trust: NIL
   none, T everywhere, a directory within it), as the form writes it:
   false, true, or the directory, through *PUT-URI-REWRITE* as a put's
   URI is; a string is written as it is given."
  (cond ((null grant) :false)
        ((eq grant t) :true)
        (t (funcall *put-uri-rewrite* (if (stringp grant) grant (namestring grant))))))

(defun json-grant (value form)
  "GRANT-JSON's VALUE read back as the write trust a receiver applies FORM
   (a list) under: NIL for false, T for true, and for a directory T when
   it admits every put of FORM, else NIL. A directory is judged where the
   export wrote it, among the form's own put URIs (both through
   *PUT-URI-REWRITE*: {tmp}/…), since neither names a path of this host;
   a list whose puts it does not all admit raises FODC0016 whichever put is
   refused first."
  (cond ((eq value :false) nil)
        ((eq value :true) t)
        (t (loop for p in (rest (jget form "primitives"))
                 for uri = (and (equal (jget p "kind") "put") (jget p "value"))
                 always (or (null uri)
                            (eql 0 (search value uri))
                            (eql 0 (search (cl-xml-vocabularies/fn::path-to-file-uri value) uri)))))))

(defun fault-message (condition)
  "CONDITION's message when it names no error code (the eight characters
   ERROR-CODE looks for), else NIL: a failure of the engine's own apply or
   of its host — what internal record of 2026-11-21's pin injects — not an outcome the
   specification defines, so not one a receiver reproduces."
  (let ((message (substitute #\Space #\Newline (princ-to-string condition))))
    (unless (loop for i from 0 to (- (length message) 8)
                  thereis (and (every #'upper-case-p (subseq message i (+ i 4)))
                               (every #'digit-char-p (subseq message (+ i 4) (+ i 8)))))
      message)))

(defun after-json (code roots puts &key (grant nil grant-p) fault scraped)
  "A list's AFTER: CODE what applying it raised (NIL for nothing), ROOTS
   its bases' trees as they are now, PUTS the texts its puts stored. With
   GRANT (a list holding a put), `grant', the write trust it was applied
   under (GRANT-JSON); with FAULT, `fault', the message of what it raised
   when that names no error code — a failure no receiver reproduces, an
   injected one (internal record of 2026-11-21's pin) or the host's storage (internal record of 2026-11-22 R4).
   With SCRAPED (ERROR-CODE's second value: CODE is the scrape of a
   condition that carries no code, not the engine's code; internal record of 2026-11-26),
   `scraped': true, and CODE written through *PUT-URI-REWRITE* as a fault
   is, so a message names no host."
  (list* :obj
         (cons "error" (cond ((null code) :null)
                             (scraped (funcall *put-uri-rewrite* code))
                             (t code)))
         (cons "trees" (cons :arr (mapcar #'node-json roots)))
         (cons "puts" (cons :arr (copy-list puts)))
         (append (when scraped (list (cons "scraped" :true)))
                 (when grant-p (list (cons "grant" (grant-json grant))))
                 (when fault (list (cons "fault" (funcall *put-uri-rewrite* fault)))))))

(defvar *cell-sink* nil
  "While CAPTURE-CELLS' cell runs, a cell whose CAR collects the entries
   CAPTURE-PUL records, newest first: the lists that cell applied.")

(defun capture-pul (thunk &key sources)
  "THUNK's value, and as a second value each non-empty list the engine
   applied while THUNK ran, in the order applied, a plist: :FORM the
   list's form written as XQ::APPLY-UPDATES was called — before its first
   edit, so every address is into the pre-update tree — :ROOTS its bases'
   roots, :AFTER its AFTER (AFTER-JSON) once APPLY-UPDATES returned or
   raised; or :REFUSED, the message, for a list whose form cannot be
   written. SOURCES, a function of no argument, answers at each list the
   roots the receiver holds itself (PUL-JSON). The engine applies every
   list itself and writes every put; nothing here changes what it does —
   an error it raises is recorded and raised on — but one thing: every list
   is applied under its checkpoint (APPLY-UPDATES' :CHECKPOINT T), a copy
   modify's too, since the AFTER of a failed list reads its trees, which a
   copy modify's application no longer restores (internal record of 2026-12-05). The checkpoint
   is an edit set since internal record of 2026-12-05 (DOM::WITH-EDIT-SET, an undo journal), the
   copy it was before its differential oracle."
  (let ((seen '()))
    (sb-int:encapsulate 'xq::write-put-texts 'pul-wire
                        (lambda (writer staged)
                          (when *stored-puts*
                            (setf (car *stored-puts*) (append (car *stored-puts*) (mapcar #'cdr staged))))
                          (funcall writer staged)))
    (sb-int:encapsulate 'xq::apply-updates 'pul-wire
                        (lambda (applier primitives &rest keys)
                          (if (null primitives)
                              (apply applier primitives keys)
                              (let ((entry (handler-case
                                               (multiple-value-bind (form roots)
                                                   (pul-json primitives
                                                             :inherit-namespaces (getf keys :inherit-namespaces t)
                                                             ;; the mode the list was applied in (internal record of 2026-11-23)
                                                             :revalidation (string-downcase (getf keys :revalidation :skip))
                                                             :sources (and sources (funcall sources)))
                                                 (list :form form :roots roots))
                                             (error (e)
                                               (list :refused (substitute #\Space #\Newline (princ-to-string e))))))
                                    (stored (list '())))
                                (push entry seen)
                                (when *cell-sink* (push entry (car *cell-sink*)))
                                (flet ((record (code &optional fault scraped)
                                         (when (getf entry :roots)
                                           (nconc entry
                                                  (list :after
                                                        (apply #'after-json code (getf entry :roots) (car stored)
                                                               :fault fault
                                                               ;; ERROR-CODE's mark (internal record of 2026-11-26)
                                                               :scraped scraped
                                                               ;; the grant a list holding a put was applied under
                                                               (when (some (lambda (p) (eq (xq::up-kind p) :put)) primitives)
                                                                 (list :grant dom:*trust-expath-file*))))))))
                                  (handler-case
                                      ;; :CHECKPOINT T: the AFTER below reads a failed
                                      ;; list's trees, a copy modify's copies included,
                                      ;; which the engine no longer restores when nothing
                                      ;; else can read them (internal record of 2026-12-05); the export keeps
                                      ;; XQUF 3.0 §8.2.3's `reflects no changes', as a
                                      ;; receiver applies it
                                      (multiple-value-prog1 (let ((*stored-puts* stored))
                                                              (apply applier primitives :checkpoint t keys))
                                        (record nil))
                                    (error (e)
                                      (multiple-value-bind (code scraped) (error-code e)
                                        (record code (fault-message e) scraped))
                                      (error e))))))))
    (unwind-protect (values (funcall thunk) (reverse seen))
      (sb-int:unencapsulate 'xq::apply-updates 'pul-wire)
      (sb-int:unencapsulate 'xq::write-put-texts 'pul-wire))))

(defun capture-cells (thunk)
  "THUNK's value, and as a second value one cell per OUTERMOST
   XQ:EVALUATE-XQUERY call THUNK made — an XQUF pin's cells are such calls
   (XQUF-U2-OUTCOME, XQUF-G-OUTCOME, the pins' own) — in the order made: a
   plist, :QUERY its text, :LISTS the entries CAPTURE-PUL recorded while it
   ran, in the order applied, :ERROR the code it raised or NIL, and
   :SCRAPED T when that code is ERROR-CODE's scrape (internal record of 2026-11-26). The third
   value counts the lists applied outside every such call, so a pin that
   reaches the facility another way is seen, not lost."
  (let ((cells '()) (inside nil))
    (multiple-value-bind (value lists)
        (capture-pul
         (lambda ()
           (sb-int:encapsulate 'xq:evaluate-xquery 'pul-wire-cells
                               (lambda (evaluate query &rest keys)
                                 (if inside
                                     (apply evaluate query keys)
                                     (let ((sink (list '()))
                                           (code nil)
                                           (scraped nil))
                                       (unwind-protect
                                            (handler-case (let ((*cell-sink* sink))
                                                            (setf inside t)
                                                            (unwind-protect (apply evaluate query keys)
                                                              (setf inside nil)))
                                              (error (e) (multiple-value-setq (code scraped) (error-code e)) (error e)))
                                         (push (list* :query query :lists (reverse (car sink)) :error code
                                                      ;; ERROR-CODE's mark (internal record of 2026-11-26)
                                                      (when scraped (list :scraped t)))
                                               cells))))))
           (unwind-protect (funcall thunk)
             (sb-int:unencapsulate 'xq:evaluate-xquery 'pul-wire-cells))))
      (values value
              (reverse cells)
              (- (length lists) (loop for cell in cells sum (length (getf cell :lists))))))))

(defun jget (object key)
  "KEY's value in the JSON model's OBJECT."
  (cdr (assoc key (rest object) :test #'string=)))

(defun write-xml (node out)
  "NODE, in the canonical form, as XML text to OUT: every element
   declaring each namespace in scope on it, so the parse of the text has
   exactly its in-scope namespaces. The reader rebuilds content and carried
   trees this way; the text says nothing of types, which STAMP-TYPES gives
   the parse after."
  (labels ((esc (s attribute-p)
             (loop for ch across s
                   do (case ch
                        (#\& (write-string "&amp;" out))
                        (#\< (write-string "&lt;" out))
                        (#\> (write-string "&gt;" out))
                        (#\" (if attribute-p (write-string "&quot;" out) (write-char ch out)))
                        (t (write-char ch out)))))
           (qname (name)
             (let ((prefix (jget name "prefix")))
               (format nil "~:[~a:~;~*~]~a" (string= prefix "") prefix (jget name "local")))))
    (let ((kind (jget node "kind")))
      (cond ((string= kind "document")
             (dolist (c (rest (jget node "children"))) (write-xml c out)))
            ((string= kind "element")
             (let ((q (qname (jget node "name"))))
               (format out "<~a" q)
               (dolist (b (rest (jget node "namespaces")))
                 (let ((prefix (jget b "prefix")))
                   (format out " xmlns~:[:~a~;~*~]=\"" (string= prefix "") prefix)
                   (esc (jget b "uri") t)
                   (write-char #\" out)))
               (dolist (a (rest (jget node "attributes")))
                 (format out " ~a=\"" (qname (jget a "name")))
                 (esc (jget a "value") t)
                 (write-char #\" out))
               (write-char #\> out)
               (dolist (c (rest (jget node "children"))) (write-xml c out))
               (format out "</~a>" q)))
            ((string= kind "text") (esc (jget node "value") nil))
            ((string= kind "comment") (format out "<!--~a-->" (jget node "value")))
            ((string= kind "processing-instruction")
             (format out "<?~a ~a?>" (jget node "target") (jget node "value")))
            (t (error "pul-wire: no XML text for a ~a" kind))))))

(defun stamp-types (node json)
  "Give NODE, parsed from JSON's text (WRITE-XML), JSON's type and id
   kind, which the text cannot say: a type other than its kind's
   unvalidated default (xs:untyped, xs:untypedAtomic) annotated
   (DOM::ANNOTATE-PIECE-NODE), its id kind then following from it; else
   an is-id or is-idrefs made the node's mark (DOM::MARK-PIECE-NODE-ID-KIND),
   as DOM:PD-CARRY-TYPE carries one or the other. An element's attributes
   are matched by name, its children and a document's by position. NODE."
  (let ((kind (jget json "kind")))
    (when (member kind '("element" "attribute") :test #'string=)
      (let ((type (jget json "type")))
        (cond ((and (stringp type)
                    (not (member type '("Q{http://www.w3.org/2001/XMLSchema}untyped"
                                        "Q{http://www.w3.org/2001/XMLSchema}untypedAtomic")
                                 :test #'string=)))
               (let ((close (position #\} type)))
                 (dom::annotate-piece-node node (subseq type 2 close) (subseq type (1+ close)))))
              ((eq (jget json "is-id") :true) (dom::mark-piece-node-id-kind node :id))
              ((eq (jget json "is-idrefs") :true) (dom::mark-piece-node-id-kind node :idref)))))
    (when (string= kind "element")
      (dolist (a (rest (jget json "attributes")))
        (let ((name (jget a "name")))
          (stamp-types (find-if (lambda (n) (and (string= (dom:local-name n) (jget name "local"))
                                                 (string= (or (dom:namespace-uri n) "") (jget name "uri"))))
                                (dom:attributes node))
                       a))))
    (when (member kind '("element" "document") :test #'string=)
      (loop for c in (dom:child-nodes node)
            for j in (rest (jget json "children"))
            do (stamp-types c j)))
    node))

(defun content-nodes (content)
  "CONTENT, a primitive's nodes in the canonical form, as new parentless-
   in-effect piece nodes: the children (or, for attributes, the
   attributes) of a wrapper element parsed from their text, as the
   engine's own insertion sequence is the content of a constructed element
   (XQ::INSERTION-SEQUENCE), each with its types (STAMP-TYPES)."
  (when content
    (let* ((attributes-p (every (lambda (n) (string= (jget n "kind") "attribute")) content))
           (text (with-output-to-string (out)
                   (write-string "<pul-wire-content" out)
                   (if attributes-p
                       (dolist (a content)
                         (let ((name (jget a "name")))
                           (unless (string= (jget name "uri") "")
                             (format out " xmlns:~a=\"~a\"" (jget name "prefix") (jget name "uri")))
                           (format out " ~:[~a:~;~*~]~a=\"" (string= (jget name "prefix") "")
                                   (jget name "prefix") (jget name "local"))
                           (write-xml (list :obj (cons "kind" "text") (cons "value" (jget a "value"))) out)
                           (write-char #\" out)))
                       (progn (write-char #\> out)
                              (dolist (n content) (write-xml n out))))
                   (write-string (if attributes-p "/>" "</pul-wire-content>") out)))
           (wrapper (dom:document-element (dom:pd-from-scaffold (dom:parse-xml text))))
           (nodes (copy-list (if attributes-p (dom:attributes wrapper) (dom:child-nodes wrapper)))))
      (if attributes-p
          (dolist (a content)
            (let ((name (jget a "name")))
              (stamp-types (find-if (lambda (n) (and (string= (dom:local-name n) (jget name "local"))
                                                     (string= (or (dom:namespace-uri n) "") (jget name "uri"))))
                                    nodes)
                           a)))
          (loop for n in nodes for j in content do (stamp-types n j)))
      nodes)))

(defun rebuild (tree)
  "A base the list carries as TREE (the canonical form), rebuilt by the
   receiver: a document that is well-formed XML (one element, no text at
   its top) parsed from its text, mutable (DOM:PD-FROM-SCAFFOLD); any other
   document — empty, or text at its top, as `document { }' may make one
   (XDM 3.1 §6.1) — constructed by the engine around its children parsed
   as a wrapper's content (CONTENT-NODES); any other node parsed as a
   wrapper's content and copied out parentless (FN::%COPY-OF-NODE), as a
   copy modify's copy and a constructed node are; its types given after
   (STAMP-TYPES)."
  (let ((children (rest (jget tree "children"))))
    (cond ((not (string= (jget tree "kind") "document"))
           (stamp-types (cl-xml-vocabularies/fn::%copy-of-node (first (content-nodes (list tree))))
                        tree))
          ((and (= 1 (count "element" children :key (lambda (c) (jget c "kind")) :test #'string=))
                (notany (lambda (c) (string= (jget c "kind") "text")) children))
           (stamp-types (dom:pd-from-scaffold (dom:parse-xml (with-output-to-string (out) (write-xml tree out))))
                        tree))
          (t
           (let* ((wrapper (if children
                               (dom:parent-node (first (content-nodes children)))
                               (dom:document-element (dom:pd-from-scaffold (dom:parse-xml "<pul-wire-content/>")))))
                  (document (xq:evaluate-xquery "document { node() }"
                                                :environment (eval::make-environment :context-item wrapper))))
             (stamp-types (if (listp document) (first document) document) tree))))))

(defun resolve-address (address roots)
  "The node ADDRESS names in the receiver's bases ROOTS, refused when the
   path leads nowhere or to a node of another kind than the sender saw."
  (let* ((node (nth (jget address "base") roots))
         (attribute (jget address "attribute")))
    (dolist (i (rest (jget address "path")))
      (setf node (and node (nth i (dom:child-nodes node)))))
    (when (and node (not (eq attribute :null)))
      (setf node (find-if (lambda (a) (and (string= (dom:local-name a) (jget attribute "local"))
                                           (string= (or (dom:namespace-uri a) "") (jget attribute "uri"))))
                          (dom:attributes node))))
    (unless (and node (string= (string-downcase (dom:node-type node)) (jget address "node-kind")))
      (error "pul-wire: the address ~a names no ~a in the receiver's base"
             (json-text address) (jget address "node-kind")))
    node))

(defun params-value (params)
  "A put's PARAMS as the form carries them (PARAMS-JSON: an adaptive
   serialization, or null) read back as the value fn:put#3 was given, by
   the XQuery reader; NIL for none."
  (if (stringp params)
      (let ((v (xq:evaluate-xquery params)))
        (if (listp v) v (list v)))
      nil))

(defun list-revalidation-mode (form mode)
  "The revalidation mode FORM, a list in the form, is received in: its own
   `revalidation' as XQUF 3.0 §3.1's mode, :STRICT, :LAX or :SKIP. The mode
   is the one the list was APPLIED in, which is the mode of the module that
   made it — a main module's for its snapshot (XQUF 3.0 §2.5), the library
   or main module holding a copy modify for that copy modify's
   (XQUF 3.0 §5.6) — so the export carries a mode per list, and a row's `settings'
   state its main module's alone (decision of 2026-11-24, internal record of 2026-11-24). MODE, when
   given, is the mode the receiver's host states the list was applied in
   (the export's for that list): a list whose own mode is another is
   refused, naming both, as is a MODE or a list mode that is none of the
   three. Every refusal comes before APPLY-PUL's first edit."
  (flet ((mode-keyword (text)
           (cdr (assoc text '(("strict" . :strict) ("lax" . :lax) ("skip" . :skip)) :test #'equal))))
    (let ((own (mode-keyword (jget form "revalidation")))
          (handed (and mode (mode-keyword (string-downcase (string mode))))))
      (unless own
        (error "pul-wire: revalidation ~a is none of strict, lax and skip" (jget form "revalidation")))
      (when (and mode (not handed))
        (error "pul-wire: the host's mode ~a is none of strict, lax and skip" mode))
      (when (and handed (not (eq handed own)))
        (error "pul-wire: the list's revalidation ~(~a~) is not ~(~a~), the mode its host states it was applied in"
               own handed))
      own)))

(defun apply-pul (form roots &key schemas mode)
  "Apply FORM, a list in the form (the JSON model), version 1 (the
   spike's) or 2, to the receiver's own bases ROOTS (piece-document roots,
   in the list's base order). Every refusal comes before the first edit:
   another format or version, a version 2 list that does not state where
   insertInto puts its nodes, a base whose SHA-256 is not the list's
   (another state than the one the list was computed against), a
   revalidation mode other than XQUF 3.0 §3.1's strict, lax or skip, an
   address naming nothing; then XQ::APPLY-UPDATES with :CHECK T, which
   runs upd:compatibilityCheck and the attribute constraint itself (XQUF
   3.0 §8.2.3) — the receiver's checks, never the sender's — and
   :REVALIDATION the list's mode over SCHEMAS, the schemas the receiver's
   host holds (the list carries none): the engine's own upd:revalidate
   (XQUF 3.0 §8.2.3, §8.2.4) over the marks its upd:removeType made, so a
   strict or lax list is received as it was applied. Until internal record of 2026-11-24 any
   mode but skip was refused. MODE, when given, is the mode the
   receiver's host states the list was applied in, and a list whose own is
   another is refused before the first edit (LIST-REVALIDATION-MODE;
   decision of 2026-11-24, internal record of 2026-11-24). A put's params are read back from their
   text (PARAMS-VALUE). Digests are taken in the list's own version's
   form (*FORM-VERSION*). ROOTS, edited, are returned."
  (let* ((version (jget form "version"))
         (*form-version* (if (eql version 1) 1 2))
         (revalidation nil))
    (unless (and (equal (jget form "format") "xquf-pul") (member version '(1 2)))
      (error "pul-wire: not a version 1 or 2 xquf-pul list"))
    (when (and (eql version 2) (not (equal (jget form "insert-into") "last")))
      (error "pul-wire: the list does not say where insertInto puts its nodes (version 2 states \"last\")"))
    (setf revalidation (list-revalidation-mode form mode))
    (loop for base in (rest (jget form "bases"))
          for root = (nth (jget base "id") roots)
          do (unless (and root (string= (tree-digest root) (jget base "sha256")))
               (error "pul-wire: base ~d is not the state the list was computed against (sha256 ~a)"
                      (jget base "id") (jget base "sha256"))))
    (let ((primitives
            (loop for p in (rest (jget form "primitives"))
                  for kind = (car (rassoc (jget p "kind") +kind-names+ :test #'equal))
                  collect (xq::make-update-primitive
                           :kind (or kind (error "pul-wire: no primitive ~a" (jget p "kind")))
                           :target (resolve-address (jget p "target") roots)
                           :content (if (eq kind :put)
                                        (params-value (jget p "params"))
                                        (content-nodes (rest (jget p "content"))))
                           :value (let ((v (jget p "value")))
                                    (case kind
                                      (:rename (list (jget v "prefix") (jget v "local") (jget v "uri")))
                                      ((:replace-value :put) v)
                                      (t nil)))))))
      (xq::apply-updates primitives :check t
                                    :inherit-namespaces (eq (jget form "inherit-namespaces") :true)
                                    :revalidation revalidation
                                    :schemas schemas)
      roots)))

(defun receive-updates (updates after source-root &key schemas modes)
  "The CL receiver held to one row of the export: UPDATES its lists (the
   JSON model's forms) and AFTER the engine's AFTER for each, in the order
   applied; SOURCE-ROOT a function of a source's index answering the
   receiver's own parse of it, asked once per source, whose state is then
   carried from list to list as the engine's was. Each list is applied
   (APPLY-PUL) to its bases — a source's, or its carried tree rebuilt
   (REBUILD) — nothing written (its puts' texts kept, XQ::WRITE-PUT-TEXTS
   held), fn:put's write trust the grant the engine's host gave (refused,
   FODC0016, exactly where the engine's AFTER says it was: a put is a
   capability the host grants, internal record of 2026-11-21 F3), and since internal record of 2026-11-22 the
   grant the AFTER carries (`grant', a list holding a put) — and its AFTER
   taken as the engine's was. One verdict per list: (:EXCLUDED FAULT WANT)
   when the engine's AFTER is a `fault' (FAULT-MESSAGE: an injected or a
   host's failure, which no receiver reproduces); :SAME when that AFTER is the
   engine's, text for text (the error, every tree, every stored text);
   else (:DIFFERS GOT WANT), each the AFTER's text — GOT `no base: …' for
   a list whose bases the receiver cannot hold (no tree carried, a source
   it cannot parse), which is a verdict, never an error out of here.
   SCHEMAS are the schemas the receiver's host holds, each list
   revalidated against them in the mode it carries (APPLY-PUL; internal record of 2026-11-24).
   MODES, one per list in UPDATES' order, are the modes the host states
   the lists were applied in, each handed to APPLY-PUL, which refuses a
   list whose own is another (decision of 2026-11-24, internal record of 2026-11-24); none, no check."
  (let ((held (make-hash-table)))
    (sb-int:encapsulate 'xq::write-put-texts 'pul-wire-receiver
                        (lambda (writer staged)
                          (declare (ignore writer))
                          (when *stored-puts*
                            (setf (car *stored-puts*) (append (car *stored-puts*) (mapcar #'cdr staged))))))
    (unwind-protect
         (loop for form in updates
               for want in after
               for stated = modes then (rest stated)
               collect (block one-list
                         (let* ((stored (list '()))
                                (roots (handler-case
                                           (loop for b in (rest (jget form "bases"))
                                                 collect (let ((s (jget b "source")))
                                                           (if (integerp s)
                                                               (or (gethash s held)
                                                                   (setf (gethash s held) (funcall source-root s)))
                                                               (rebuild (jget b "tree")))))
                                         (error (e)
                                           (return-from one-list
                                             (list :differs (format nil "no base: ~a" (error-code e))
                                                   (json-text want))))))
                                (grant (assoc "grant" (rest want) :test #'string=))
                                ;; (CODE SCRAPED): ERROR-CODE's values, its mark kept (internal record of 2026-11-26)
                                (raised (multiple-value-list
                                         (handler-case
                                             (let ((*stored-puts* stored)
                                                   (dom:*trust-expath-file*
                                                     (if grant
                                                         (json-grant (cdr grant) form)
                                                         (not (equal (jget want "error") "FODC0016")))))
                                               (apply-pul form roots :schemas schemas :mode (first stated))
                                               nil)
                                           (error (e) (error-code e)))))
                                ;; the grant written back as the engine's AFTER wrote it
                                (got (json-text (apply #'after-json (first raised) roots (car stored)
                                                       :scraped (second raised)
                                                       (and grant (list :grant (case (cdr grant)
                                                                                 (:false nil)
                                                                                 (:true t)
                                                                                 (t (cdr grant))))))))
                                (fault (jget want "fault"))
                                (want (json-text want)))
                           (cond (fault (list :excluded fault want))
                                 ((string= got want) :same)
                                 (t (list :differs got want))))))
      (sb-int:unencapsulate 'xq::write-put-texts 'pul-wire-receiver))))

(defun revalidate-owed (owed &key schemas)
  "A Rust receiver's handover revalidated by the engine (internal record of 2026-11-24, decision
   853). OWED, `xquf-owed' version 1, is what a strict or lax list the port
   applied without revalidating owes: its `mode' and each owed base's
   `tree' by its `id', as the list left it, upd:removeType's annotations
   included. Each tree is rebuilt (REBUILD, its types stamped) and the
   roots handed to XQ::REVALIDATE-MARKS in that mode over SCHEMAS — the
   schemas the CL host holds, the handover carrying none (decision of 2026-11-24) —
   with those in scope, as XQ::APPLY-UPDATES revalidates its marks: the
   engine's own upd:revalidate (XQUF 3.0 §8.2.3, §8.2.4), not a copy. The
   answer, `xquf-revalidated' version 1: `error' the code it raised (null
   for none), `scraped' true when that is ERROR-CODE's scrape of a
   condition carrying no code (internal record of 2026-11-26), and `trees', each owed base's tree revalidated (NODE-JSON) by
   its id — none on an error, where the sender puts its roots back (XQUF
   3.0 §8.2.3: `the resulting XDM instance reflects no changes'). Another
   format or version, or a mode that is neither strict nor lax, is refused
   before anything is rebuilt."
  (let ((mode (cdr (assoc (jget owed "mode") '(("strict" . :strict) ("lax" . :lax)) :test #'equal))))
    (unless (and (equal (jget owed "format") "xquf-owed") (eql (jget owed "version") 1))
      (error "pul-wire: not a version 1 xquf-owed handover"))
    (unless mode
      (error "pul-wire: revalidation ~a is neither strict nor lax, so nothing is owed" (jget owed "mode")))
    (let* ((owed-bases (rest (jget owed "owed")))
           (roots (mapcar (lambda (o) (rebuild (jget o "tree"))) owed-bases))
           ;; (CODE SCRAPED): ERROR-CODE's values, its mark kept (internal record of 2026-11-26)
           (raised (multiple-value-list
                    (handler-case
                        ;; outside any read extent, as APPLY-UPDATES revalidates
                        (let ((dom:*document-order-index* nil)
                              (dom::*read-borrows* '()))
                          (xq::revalidate-marks roots mode (union schemas eval:*in-scope-schema-vocabularies*))
                          nil)
                      (error (e) (error-code e)))))
           (code (first raised)))
      (list* :obj
             (cons "format" "xquf-revalidated")
             (cons "version" 1)
             (cons "error" (or code :null))
             (append (when (second raised) (list (cons "scraped" :true)))
                     (list (cons "trees" (cons :arr (unless code
                                                      (loop for o in owed-bases
                                                            for root in roots
                                                            collect (list :obj (cons "id" (jget o "id"))
                                                                          (cons "tree" (node-json root)))))))))))))

(defparameter +spike-cases+
  '(("copy-modify-insert-into" "<r xmlns:q=\"urn:q\"><a/></r>"
     "copy $c := . modify insert node <p:x xmlns:p='urn:p' a='1'>t</p:x> into $c/r return $c")
    ("insert-into-and-rename" "<r xmlns:q=\"urn:q\"><a/></r>"
     "insert node <p:x xmlns:p='urn:p' a='1'>t</p:x> into /r, rename node /r/a as 'b'"))
  "internal record of 2026-11-21's spike cases (H1): (NAME INPUT QUERY), the query evaluated
   with the parsed INPUT, mutable, as its context item. The first is a
   copy modify (XQUF 3.0 §5.6), whose list is the modify clause's and whose
   base is the copy; the second a main module's list (XQUF 3.0 §2.5) of two
   of §8.2.3's groups.")

(defun base-root (input kind)
  "The receiver's own base: INPUT parsed fresh into a piece document, or
   for an element base (a copy of an element) that document's element
   copied out parentless, as fn:copy-of and a copy modify take one."
  (let ((doc (dom:pd-from-scaffold (dom:parse-xml input))))
    (if (string= kind "element")
        (cl-xml-vocabularies/fn::%copy-of-node (dom:document-element doc))
        doc)))

(defun call-with-update-facility (thunk)
  (let ((eval::*loaded-extensions* (adjoin :xquery-update eval::*loaded-extensions*)))
    (funcall thunk)))

(defun spike-case-json (name input query)
  "One case evaluated by the engine: its list as captured and its bases'
   trees after the engine applied it, each in the form."
  (multiple-value-bind (value lists)
      (call-with-update-facility
       (lambda ()
         (capture-pul
          (lambda ()
            (xq:evaluate-xquery query :environment (eval::make-environment
                                                    :context-item (dom:pd-from-scaffold (dom:parse-xml input))))))))
    (declare (ignore value))
    (unless (= (length lists) 1)
      (error "pul-wire: ~a applied ~d lists, not one" name (length lists)))
    (let ((entry (first lists)))
      (list :obj (cons "name" name) (cons "input" input) (cons "query" query)
            (cons "list" (getf entry :form))
            (cons "result" (cons :arr (mapcar #'node-json (getf entry :roots))))))))

(defun jset (object key value)
  "A copy of OBJECT with KEY's value VALUE, in KEY's place."
  (cons :obj (mapcar (lambda (m) (if (string= (car m) key) (cons key value) m)) (rest object))))

(defun spike-refusals (case)
  "Two lists a receiver must refuse before any edit, made from CASE's (a
   main module's) list as a sender that did not check would send them:
   its base's SHA-256 altered (a list computed on another state), and a
   second rename of the rename's target appended (XQUF 3.0 §8.2.3,
   upd:compatibilityCheck: XUDY0015)."
  (let* ((form (jget case "list"))
         (bases (rest (jget form "bases")))
         (primitives (rest (jget form "primitives")))
         (rename (find "rename" primitives :key (lambda (p) (jget p "kind")) :test #'equal)))
    (list (list :obj (cons "name" "base-altered") (cons "input" (jget case "input"))
                (cons "list" (jset form "bases"
                                   (cons :arr (cons (jset (first bases) "sha256" (make-string 64 :initial-element #\0))
                                                    (rest bases)))))
                (cons "expect" "base"))
          (list :obj (cons "name" "two-renames") (cons "input" (jget case "input"))
                (cons "list" (jset form "primitives"
                                   (cons :arr (append primitives
                                                      (list (jset (jset rename "order" (length primitives))
                                                                  "value" (name-json "" "c" "")))))))
                (cons "expect" "XUDY0015")))))

(defun export-spike (path)
  "Write the spike's cases (+SPIKE-CASES+, each evaluated by the engine)
   and its two refusals to PATH, one JSON value and a newline."
  (let* ((cases (loop for (name input query) in +spike-cases+
                      collect (spike-case-json name input query)))
         (form (list :obj (cons "format" "xquf-pul-cases") (cons "version" 1)
                     (cons "cases" (cons :arr cases))
                     (cons "refusals" (cons :arr (spike-refusals (second cases)))))))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-json form out)
      (terpri out))
    path))

(defun check-spike (path)
  "The CL receiver held to the export at PATH: the file re-encodes byte
   for byte; each case's list, applied by APPLY-PUL to a fresh parse of
   its input, gives the engine's own result tree; each refusal is refused
   for its reason and leaves the base as it was. Trees are compared in
   the form of the file's lists' version (*FORM-VERSION*: internal record of 2026-11-21's
   spike.json is version 1). One row per check printed; the number failed
   returned."
  (let* ((text (string-right-trim '(#\Newline)
                                  (with-open-file (in path :external-format :utf-8)
                                    (let ((s (make-string (file-length in))))
                                      (subseq s 0 (read-sequence s in))))))
         (form (read-json text))
         (*form-version* (if (eql (jget (jget (second (jget form "cases")) "list") "version") 1) 1 2))
         (failed 0))
    (flet ((row (name ok detail)
             (unless ok (incf failed))
             (format t "~&PUL-WIRE ~a~c~:[FAIL~;ok~]~c~a~%" name #\Tab ok #\Tab detail)))
      (row "re-encode" (string= (json-text form) text) (format nil "~d characters" (length text)))
      (dolist (case (rest (jget form "cases")))
        (let* ((list (jget case "list"))
               (roots (mapcar (lambda (b) (base-root (jget case "input") (jget b "kind")))
                              (rest (jget list "bases"))))
               (got (handler-case (json-text (cons :arr (mapcar #'node-json (apply-pul list roots))))
                      (error (e) (format nil "ERROR ~a" e))))
               (want (json-text (jget case "result"))))
          (row (jget case "name") (string= got want) (if (string= got want) "the engine's tree" got))))
      (dolist (refusal (rest (jget form "refusals")))
        (let* ((list (jget refusal "list"))
               (roots (mapcar (lambda (b) (base-root (jget refusal "input") (jget b "kind")))
                              (rest (jget list "bases"))))
               (before (mapcar #'tree-digest roots))
               (message (handler-case (progn (apply-pul list roots) "applied")
                          (error (e) (princ-to-string e))))
               (expect (jget refusal "expect"))
               (reason-p (search (if (string= expect "base") "is not the state" expect) message))
               (unchanged-p (equal before (mapcar #'tree-digest roots))))
          (row (jget refusal "name") (and reason-p unchanged-p)
               (format nil "~:[base edited~;base unchanged~]: ~a" unchanged-p
                       (substitute #\Space #\Newline message))))))
    failed))
