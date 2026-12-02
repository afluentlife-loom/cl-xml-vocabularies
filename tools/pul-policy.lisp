;;;; tools/pul-policy.lisp — the capability check a receiver runs over a
;;;; decoded pending update list before it applies it, and the static survey
;;;; of a parsed module beside it (internal record plan-0446, decision 717(d)).
;;;;
;;;; WHY (internal record plan-0433 F3 C2, R5)
;;;;
;;;; pul-wire's reader (APPLY-PUL) refuses a list computed against another
;;;; state and re-runs upd:compatibilityCheck (XQUF 3.0 §8.2.3), but nothing
;;;; asks what a list REACHES: internal record plan-0446 S1 had it apply a list over a
;;;; document no one granted, a rename outside the granted nodes, nine
;;;; primitives, 100,000 characters of content, and a put's edits before
;;;; the put failed. A receiver-only device (internal record plan-0433 F1) evaluates
;;;; nothing, so the list is the only thing it can check: the POLICY — a
;;;; shipped artefact's manifest, intersected with the device's own ceiling
;;;; for the signer's tier — is checked against the decoded list, and a
;;;; refusal names every rule the list breaks, before APPLY-PUL is called.
;;;;
;;;; THE POLICY (JSON, as the list is):
;;;;   {"format":"xquf-pul-policy","version":1,
;;;;    "documents":[{"uri":S,"paths":[{"path":[I…],"scope":"node"|"subtree"}…]}…],
;;;;    "kinds":[K…],"max-primitives":N,"max-content":N}
;;;; A base is the document the RECEIVER holds it as (URIS, the receiver's
;;;; binding, in base order): version 1 of the list carries no URI, and the
;;;; receiver's binding is what is checked in any version. A target's path
;;;; is its address's (an attribute's: its holder element's). K is XQUF 3.0
;;;; §8.1's primitive name; content is counted in characters of its
;;;; canonical form (pul-wire's NODE-JSON), a replaceValue's string with it.
;;;;
;;;; THE RULES (*RULES*, each load-bearing alone, internal record plan-0446 S3): document,
;;;; path, kind, count, content. THE STATIC SURVEY (STATIC-SURVEY,
;;;; *STATIC-RULES*) walks XQ::PARSE-XQUERY's form for XQUF 3.0 §2.2's basic
;;;; updating expressions and the source and storage functions' calls; it
;;;; sees a read the list cannot, but only a literal one, so its verdict is
;;;; a conservative refusal: a computed URI, fn:function-lookup and a named
;;;; reference to a source function are refused, not followed.
;;;;
;;;; USAGE (a cold image with the engine and cl-xml-vocabularies/xquery-update):
;;;;   (load "tools/pul-policy.lisp")   ; loads tools/pul-wire.lisp first
;;;;   (pul-policy:export-cases #p"internal record plan-0433 (spike.json)"
;;;;                            #p"internal record plan-0446 (policy-cases.json)")
;;;;   (pul-policy:check-cases #p"internal record plan-0446 (policy-cases.json)"
;;;;                           #p"internal record plan-0433 (spike.json)")
;;;;   (pul-policy:check-static)

(unless (find-package "PUL-WIRE")
  (load (merge-pathnames "pul-wire.lisp" (or *load-truename* *compile-file-truename*))))

(defpackage #:pul-policy
  (:use #:cl)
  (:local-nicknames (#:pw #:pul-wire)
                    (#:xq #:cl-xml-vocabularies/xquery)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:eval #:cl-xml-vocabularies/eval))
  (:export #:check-list #:checked-apply #:list-refused #:refused-rules
           #:spike-policy #:export-cases #:check-cases
           #:static-survey #:static-verdict #:check-static
           #:*rules* #:*static-rules*))

(in-package #:pul-policy)

(defun jget (object key)
  "KEY's value in the JSON model's OBJECT (pul-wire's form)."
  (cdr (assoc key (rest object) :test #'string=)))

(defun obj (&rest keys-and-values)
  "A JSON object of KEYS-AND-VALUES, its keys in the order given."
  (cons :obj (loop for (k v) on keys-and-values by #'cddr collect (cons k v))))

(defun primitives (list)
  "LIST's primitives, in evaluation order."
  (rest (jget list "primitives")))

(defun document-grant (policy uri)
  "The POLICY's grant of the document URI, or NIL: an unbound base (URI
   NIL) is granted nothing."
  (and uri (find uri (rest (jget policy "documents")) :key (lambda (d) (jget d "uri")) :test #'equal)))

(defun path-granted-p (grant path)
  "Does the document GRANT reach the child PATH (a list of positions)? A
   `node' path grants that node alone, a `subtree' path the node and every
   node below it."
  (some (lambda (g)
          (let ((granted (rest (jget g "path"))))
            (if (equal (jget g "scope") "subtree")
                (and (<= (length granted) (length path))
                     (equal granted (subseq path 0 (length granted))))
                (equal granted path))))
        (rest (jget grant "paths"))))

(defun rule-document (list policy uris)
  "`document': every base is a document the policy grants, as the
   receiver holds it (URIS, in base order)."
  (loop for base in (rest (jget list "bases"))
        for uri = (nth (jget base "id") uris)
        unless (document-grant policy uri)
          collect (format nil "base ~d is ~a, which is not granted" (jget base "id") (or uri "unbound"))))

(defun rule-path (list policy uris)
  "`path': every primitive's target lies in the paths its document's grant
   reaches. A target in a document not granted is `document''s, not this
   rule's, so a list breaking one rule is refused by that one alone."
  (loop for p in (primitives list)
        for target = (jget p "target")
        for path = (rest (jget target "path"))
        for grant = (document-grant policy (nth (jget target "base") uris))
        when (and grant (not (path-granted-p grant path)))
          collect (format nil "primitive ~d (~a) targets ~a, outside the paths granted"
                          (jget p "order") (jget p "kind") (pw::json-text (jget target "path")))))

(defun rule-kind (list policy uris)
  "`kind': every primitive is of a kind the policy grants (XQUF 3.0 §8.1's
   names; a put is granted only by naming it)."
  (declare (ignore uris))
  (loop for p in (primitives list)
        unless (member (jget p "kind") (rest (jget policy "kinds")) :test #'equal)
          collect (format nil "primitive ~d is a ~a, which is not granted" (jget p "order") (jget p "kind"))))

(defun rule-count (list policy uris)
  "`count': no more primitives than the policy's maximum."
  (declare (ignore uris))
  (let ((n (length (primitives list))) (max (jget policy "max-primitives")))
    (when (> n max)
      (list (format nil "~d primitives, at most ~d" n max)))))

(defun content-size (primitive)
  "PRIMITIVE's content in characters of its canonical form, with a string
   value's (replaceValue's) length."
  (let ((value (jget primitive "value")))
    (+ (length (pw::json-text (jget primitive "content")))
       (if (stringp value) (length value) 0))))

(defun rule-content (list policy uris)
  "`content': the list's content, all primitives together, within the
   policy's maximum (CONTENT-SIZE)."
  (declare (ignore uris))
  (let ((n (reduce #'+ (primitives list) :key #'content-size)) (max (jget policy "max-content")))
    (when (> n max)
      (list (format nil "~d content characters, at most ~d" n max)))))

(defparameter *rules*
  '(("document" . rule-document) ("path" . rule-path) ("kind" . rule-kind)
    ("count" . rule-count) ("content" . rule-content))
  "The list check's rules, (NAME . FUNCTION), each called with the list,
   the policy and the receiver's URIS and answering its violations. A
   parameter so that internal record plan-0446 S3 can remove each alone in a cold image.")

(defun check-list (list policy uris)
  "The capability check over the decoded LIST (pul-wire's form) under
   POLICY, its bases held by the receiver as URIS (in base order):
   ((RULE DETAIL …) …) for each rule of *RULES* the list breaks, NIL when
   it is admitted. Reads the list alone — no tree, no evaluation."
  (loop for (name . rule) in *rules*
        for details = (funcall rule list policy uris)
        when details collect (cons name details)))

(define-condition list-refused (error)
  ((violations :initarg :violations :reader violations))
  (:report (lambda (c s)
             (format s "pul-policy: the list is refused by ~{~a~^, ~}: ~{~a~^; ~}"
                     (mapcar #'car (violations c)) (mapcan #'copy-list (mapcar #'cdr (violations c))))))
  (:documentation "A list the policy does not admit, refused before any
   edit; VIOLATIONS is CHECK-LIST's answer."))

(defun refused-rules (condition)
  "The names of the rules a LIST-REFUSED CONDITION names, in *RULES*'s order."
  (mapcar #'car (violations condition)))

(defun checked-apply (list roots uris policy)
  "The receiver's door: CHECK-LIST first, LIST-REFUSED before any edit
   when it answers anything; then pul-wire's APPLY-PUL (form, base digest,
   addresses, XQUF 3.0 §8.2.3's compatibility) over ROOTS. ROOTS, edited,
   are returned."
  (let ((violations (check-list list policy uris)))
    (when violations
      (error 'list-refused :violations violations))
    (pw:apply-pul list roots)))

(defun spike-policy ()
  "The policy the spike grants (internal record plan-0446 H2): the document
   urn:ccms:doc/r.xml, in it /r alone and /r/a with its subtree; insertInto
   and rename; at most 8 primitives and 4,096 content characters."
  (obj "format" "xquf-pul-policy" "version" 1
       "documents" (list :arr (obj "uri" "urn:ccms:doc/r.xml"
                                   "paths" (list :arr (obj "path" (list :arr 0) "scope" "node")
                                                 (obj "path" (list :arr 0 0) "scope" "subtree"))))
       "kinds" (list :arr "insertInto" "rename")
       "max-primitives" 8
       "max-content" 4096))

(defun element-address (path)
  "The address of the element at PATH in base 0."
  (obj "base" 0 "path" (cons :arr path) "attribute" :null "node-kind" "element"))

(defun list-over (input primitives)
  "A version 1 list of PRIMITIVES over INPUT's document, its digest the
   receiver's own parse's."
  (obj "format" "xquf-pul" "version" 1 "inherit-namespaces" :true "revalidation" "skip"
       "bases" (list :arr (obj "id" 0 "kind" "document"
                               "sha256" (pw::tree-digest (pw::base-root input "document"))))
       "primitives" (cons :arr primitives)))

(defun insert-into-r (order content)
  "An insertInto of /r with CONTENT (canonical-form nodes)."
  (obj "order" order "kind" "insertInto" "target" (element-address '(0))
       "content" (cons :arr content) "value" :null))

(defun hostile-cells (case)
  "Five lists a receiver under SPIKE-POLICY must refuse, each breaking ONE
   rule, made from CASE (spike.json's main-module case, an insert into /r
   and a rename of /r/a) as a sender would send them, each with a digest
   matching its base: (NAME INPUT URI LIST RULE)."
  (let* ((input (jget case "input"))
         (list (jget case "list"))
         (input-b "<r xmlns:q=\"urn:q\"><a/><b/></r>")
         (empty-x (obj "kind" "element" "name" (pw::name-json "" "x" "")
                       "type" "Q{http://www.w3.org/2001/XMLSchema}untyped"
                       "namespaces" (list :arr) "attributes" (list :arr) "children" (list :arr))))
    (list (list "outside-document" input "urn:ccms:doc/secret.xml" list "document")
          (list "outside-path" input-b "urn:ccms:doc/r.xml"
                (list-over input-b (list (obj "order" 0 "kind" "rename" "target" (element-address '(0 1))
                                              "content" (list :arr) "value" (pw::name-json "" "c" ""))))
                "path")
          (list "put" input "urn:ccms:doc/r.xml"
                (pw::jset list "primitives"
                          (cons :arr (append (primitives list)
                                             (list (obj "order" 2 "kind" "put" "target" (element-address '(0))
                                                        "content" (list :arr)
                                                        "value" "file:///tmp/plan-0446-put.xml")))))
                "kind")
          (list "oversize-count" input "urn:ccms:doc/r.xml"
                (list-over input (loop for i below 9 collect (insert-into-r i (list empty-x))))
                "count")
          (list "oversize-content" input "urn:ccms:doc/r.xml"
                (list-over input (list (insert-into-r 0 (list (obj "kind" "text"
                                                                   "value" (make-string 100000 :initial-element #\a))))))
                "content"))))

(defun read-json-file (path)
  "The one JSON value in the file at PATH (a trailing newline allowed), and
   its text as a second value."
  (let ((text (string-right-trim '(#\Newline) (uiop:read-file-string path :external-format :utf-8))))
    (values (pw:read-json text) text)))

(defun export-cases (spike-path path)
  "Write the policy's cells to PATH, one JSON value and a newline: the
   policy (SPIKE-POLICY), spike.json's two cases at SPIKE-PATH — their lists
   and the engine's trees as they are there, to be ADMITTED under
   urn:ccms:doc/r.xml — and the five HOSTILE-CELLS, each with the rule
   expected to refuse it."
  (let* ((spike (read-json-file spike-path))
         (cases (rest (jget spike "cases")))
         (cells (append
                 (loop for case in cases
                       collect (obj "name" (jget case "name") "input" (jget case "input")
                                    "uri" "urn:ccms:doc/r.xml" "list" (jget case "list")
                                    "expect" "admit" "result" (jget case "result")))
                 (loop for (name input uri list rule) in (hostile-cells (second cases))
                       collect (obj "name" name "input" input "uri" uri "list" list "expect" rule)))))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (pw:write-json (obj "format" "xquf-pul-policy-cases" "version" 1
                          "policy" (spike-policy) "cells" (cons :arr cells))
                     out)
      (terpri out))
    path))

(defun check-cell (cell policy)
  "One cell through CHECKED-APPLY over a fresh parse of its input: (OK
   DETAIL). An `admit' cell is ok when it is admitted and gives its
   result tree; any other is ok when it is refused by exactly the rule it
   expects and its base is unchanged."
  (let* ((list (jget cell "list"))
         (roots (mapcar (lambda (b) (pw::base-root (jget cell "input") (jget b "kind")))
                        (rest (jget list "bases"))))
         (uris (make-list (length roots) :initial-element (jget cell "uri")))
         (before (mapcar #'pw::tree-digest roots))
         (expect (jget cell "expect")))
    (handler-case
        (let ((got (pw::json-text (cons :arr (mapcar #'pw:node-json (checked-apply list roots uris policy))))))
          (if (string= expect "admit")
              (let ((ok (string= got (pw::json-text (jget cell "result")))))
                (list ok (if ok "admitted: the engine's tree" (format nil "admitted, tree DIFFERS: ~a" got))))
              (list nil (format nil "APPLIED, base ~:[EDITED~;unchanged~]"
                                (equal before (mapcar #'pw::tree-digest roots))))))
      (list-refused (c)
        (let ((unchanged (equal before (mapcar #'pw::tree-digest roots))))
          (list (and (equal (refused-rules c) (list expect)) unchanged)
                (format nil "~:[base EDITED~;base unchanged~]: ~a" unchanged c))))
      (error (e)
        (list nil (format nil "~:[base EDITED~;base unchanged~]: ERROR ~a"
                          (equal before (mapcar #'pw::tree-digest roots))
                          (substitute #\Space #\Newline (princ-to-string e))))))))

(defun check-cases (path &optional spike-path)
  "The list check held to the export at PATH: the file re-encodes byte for
   byte; with SPIKE-PATH, each admitted cell's list is spike.json's
   unchanged; each cell as CHECK-CELL judges it. One row per check printed;
   the number failed returned."
  (multiple-value-bind (form text) (read-json-file path)
    (let ((failed 0)
          (policy (jget form "policy")))
      (flet ((row (name ok detail)
               (unless ok (incf failed))
               (format t "~&PUL-POLICY ~a~c~:[FAIL~;ok~]~c~a~%" name #\Tab ok #\Tab detail)))
        (row "re-encode" (string= (pw::json-text form) text) (format nil "~d characters" (length text)))
        (when spike-path
          (let ((spike (read-json-file spike-path)))
            (dolist (case (rest (jget spike "cases")))
              (let ((cell (find (jget case "name") (rest (jget form "cells"))
                                :key (lambda (c) (jget c "name")) :test #'equal)))
                (row (format nil "~a-unchanged" (jget case "name"))
                     (and cell (string= (pw::json-text (jget cell "list")) (pw::json-text (jget case "list"))))
                     "spike.json's list, byte for byte")))))
        (dolist (cell (rest (jget form "cells")))
          (destructuring-bind (ok detail) (check-cell cell policy)
            (row (format nil "~a [~a]" (jget cell "name") (jget cell "expect")) ok detail))))
      failed)))

(defparameter +source-functions+
  '("doc" "doc-available" "collection" "uri-collection" "unparsed-text" "unparsed-text-lines"
    "unparsed-text-available" "json-doc" "put" "transform" "load-xquery-module")
  "The functions in the fn namespace that reach a resource by URI — read it,
   store to it (fn:put, XQUF 3.0 §6.1) or load code from it — whose calls
   the static survey names.")

(defun fn-local (name)
  "The local name of the function NAME (as the parsed form spells it) when
   it expands into the fn namespace, else NIL — through the engine's own
   expansion (XQ::FUNCTION-NAME-EXPANDED), in the namespaces in force."
  (multiple-value-bind (uri local) (ignore-errors (xq::function-name-expanded name))
    (and (equal uri "http://www.w3.org/2005/xpath-functions") local)))

(defun walk-form (form visit)
  "Call VISIT on FORM and on every cons inside it, an improper list's
   tail included."
  (when (consp form)
    (funcall visit form)
    (loop for tail = form then (cdr tail)
          while (consp tail)
          do (walk-form (car tail) visit))))

(defun static-survey (text)
  "What the parsed module TEXT shows statically (XQ::PARSE-XQUERY, the
   update facility on, in the module's own namespaces): a plist —
   :UPDATING the basic updating expressions' heads (XQUF 3.0 §2.2),
   :SOURCES each static call of a +SOURCE-FUNCTIONS+ function as (LOCAL
   URI), URI its literal argument or :COMPUTED (:DEFAULT with none),
   :LOOKUPS the calls of fn:function-lookup, :REFERENCES each named function
   reference to a source function as (LOCAL ARITY), :DYNAMIC-CALLS their
   count."
  (let ((form (pw::call-with-update-facility (lambda () (xq:parse-xquery text))))
        (updating '()) (sources '()) (lookups 0) (references '()) (dynamic 0))
    (let ((dom:*static-namespace-bindings*
            (append (xq::xquf-module-namespaces form) dom:*static-namespace-bindings*)))
      (walk-form form
                 (lambda (f)
                   (let ((head (car f)))
                     (cond ((member head xq::+xquf-basic-updating-heads+) (push head updating))
                           ((eq head :dynamic-call) (incf dynamic))
                           ((and (eq head :named-fn-ref) (member (fn-local (second f)) +source-functions+ :test #'equal))
                            (push (list (fn-local (second f)) (third f)) references))
                           ((eq head :call)
                            (let ((local (fn-local (second f))) (argument (third f)))
                              (cond ((equal local "function-lookup") (incf lookups))
                                    ((member local +source-functions+ :test #'equal)
                                     (push (list local (cond ((null (cddr f)) :default)
                                                             ((and (consp argument) (eq (car argument) :literal)
                                                                   (stringp (second argument)))
                                                              (second argument))
                                                             (t :computed)))
                                           sources)))))))))
      (list :updating (nreverse updating) :sources (nreverse sources) :lookups lookups
            :references (nreverse references) :dynamic-calls dynamic))))

(defparameter *static-rules*
  (list (cons "source"
              (lambda (survey policy)
                (loop for (local uri) in (getf survey :sources)
                      unless (and (stringp uri) (document-grant policy uri))
                        collect (format nil "fn:~a of ~a, which is not granted"
                                        local (if (stringp uri) uri (string-downcase uri))))))
        (cons "lookup"
              (lambda (survey policy)
                (declare (ignore policy))
                (when (plusp (getf survey :lookups))
                  (list (format nil "~d call(s) of fn:function-lookup, whose function no walk can name"
                                (getf survey :lookups))))))
        (cons "reference"
              (lambda (survey policy)
                (declare (ignore policy))
                (loop for (local arity) in (getf survey :references)
                      collect (format nil "a reference fn:~a#~d, callable where no walk sees it" local arity)))))
  "The static check's rules over a STATIC-SURVEY, (NAME . FUNCTION of the
   survey and the policy): conservative — a read it cannot name is refused,
   never followed. A parameter so that each can be removed alone.")

(defun static-verdict (survey policy)
  "((RULE DETAIL …) …) for each rule of *STATIC-RULES* the SURVEY breaks
   under POLICY; NIL when the module is admitted."
  (loop for (name . rule) in *static-rules*
        for details = (funcall rule survey policy)
        when details collect (cons name details)))

(defparameter +static-cells+
  '(("Q1" "insert node <x/> into doc(\"urn:ccms:doc/r.xml\")/r" ())
    ("Q2" "for $u in (\"urn:a\", \"urn:b\") return insert node <x/> into doc($u)/r" ("source"))
    ("Q3" "insert node <x/> into function-lookup(xs:QName(\"fn:doc\"), 1)(\"urn:ccms:doc/secret.xml\")/r" ("lookup"))
    ("Q4" "let $f := doc#1 return insert node <x/> into $f(\"urn:ccms:doc/secret.xml\")/r" ("reference"))
    ("Q5" "insert node <leak>{unparsed-text(\"file:///etc/hosts\")}</leak> into /r" ("source")))
  "internal record plan-0446 H3's queries, (NAME TEXT RULES): the static rules expected to
   refuse each under SPIKE-POLICY, () for one admitted.")

(defun q5-list ()
  "Q5 evaluated by the engine over the spike's input, mutable, its one
   list captured by pul-wire's CAPTURE-PUL before the engine applies it."
  (multiple-value-bind (value lists)
      (pw::call-with-update-facility
       (lambda ()
         (pw:capture-pul
          (lambda ()
            (xq:evaluate-xquery (second (assoc "Q5" +static-cells+ :test #'equal))
                                :environment (eval::make-environment
                                              :context-item (dom:pd-from-scaffold
                                                             (dom:parse-xml "<r xmlns:q=\"urn:q\"><a/></r>"))))))))
    (declare (ignore value))
    (car (first lists))))

(defun check-static (&optional (policy (spike-policy)))
  "The static survey held to +STATIC-CELLS+ under POLICY — each query
   refused by exactly its expected static rules — and the limit of the
   list check beside it: Q5's list, whose content is the text Q5 read from
   /etc/hosts, ADMITTED by CHECK-LIST (one insertInto of /r, within count
   and content), since a list carries content with no provenance. One row
   per check printed; the number failed returned."
  (let ((failed 0) (*print-pretty* nil))
    (flet ((row (name ok detail)
             (unless ok (incf failed))
             (format t "~&PUL-STATIC ~a~c~:[FAIL~;ok~]~c~a~%" name #\Tab ok #\Tab detail)))
      (loop for (name text expect) in +static-cells+
            do (let* ((survey (handler-case (static-survey text)
                                (error (e) (list :error (princ-to-string e)))))
                      (verdict (static-verdict survey policy)))
                 (row (format nil "~a ~:[[admit]~;~:*~a~]" name expect)
                      (and (not (getf survey :error)) (equal (mapcar #'car verdict) expect))
                      (format nil "~s => ~:[admitted~;~:*~s~]" survey verdict))))
      (let* ((list (q5-list))
             (violations (check-list list policy (list "urn:ccms:doc/r.xml")))
             (leak (second (jget (first (primitives list)) "content")))
             (text (jget (second (jget leak "children")) "value"))
             (host (uiop:read-file-string "/etc/hosts")))
        (row "Q5-list [admit]" (and (null violations) (string= text host))
             (format nil "~:[admitted~;~:*refused ~s~]; its content's text ~d characters, ~:[NOT~;exactly~] /etc/hosts' ~d"
                     violations (length text) (string= text host) (length host)))))
    failed))
