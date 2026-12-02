;;;; xforms/test/fe3-three-uses.lisp — intel-fe E3 (2026-10-22): the three
;;;; uses of form partial validation end to end, one worked example each
;;;; (docs/backlog/form-partial-validation.xhtml, "The use cases (David:
;;;; 'All')"):
;;;;
;;;;   1. LIVE FEEDBACK WHILE EDITING — "Every field and group shows valid,
;;;;      still needed or wrong. Each edit re-judges only what it touches."
;;;;      An address form edited field by field. After each edit, each
;;;;      control's state (validity, hint, value as written) is the one
;;;;      written here from the schema. It equals a fresh judgement of the
;;;;      same instance, and it equals what the SwiftUI target decodes from
;;;;      the model's own change feed. The judgement is the same object
;;;;      throughout: each value edit is told to it (xsd:rejudge), never
;;;;      judged afresh.
;;;;   2. DRAFTS AND MULTI-PAGE FORMS — "One page's subtree can be validated,
;;;;      or a half-done instance saved. Pending obligations are allowed;
;;;;      only violations are reported." A two-page application saved half
;;;;      done: the save succeeds and reports its violation, and lists what
;;;;      is still to fill. Each page is judged alone. The saved draft,
;;;;      reloaded, is in the same state. Submission refuses while anything
;;;;      is pending, in the model and in each target.
;;;;   3. A FRAGMENT CHECKED "VALID SO FAR" — "A backend checks part of an
;;;;      instance for 'valid so far' and answers with what would complete
;;;;      it." An address inside a message envelope, never its document's
;;;;      root, judged on its own. The answer is the completion set.
;;;;
;;;; Each example is inline text with a nested twin (use 1 and 2: the
;;;; controls in an outer group; use 3: the fragment inside an envelope,
;;;; with the fragment as a document of its own as the top-level twin).

(in-package #:cl-xml-vocabularies-xforms/test)

;;; ── 1. live feedback while editing ───────────────────────────────────

(defun fe3-address-form (instance &key nested)
  "The address form (E2's schema, +FE2-SCHEMA+) over INSTANCE with a bind
   per field — street and city required — and an input bound to each."
  (let ((body "<xf:group id='addr' ref='.'><xf:label>Address</xf:label><xf:input id='streetIn' bind='street'><xf:label>Street</xf:label></xf:input><xf:input id='postcodeIn' bind='postcode'><xf:label>Postcode</xf:label></xf:input><xf:input id='cityIn' bind='city'><xf:label>City</xf:label></xf:input></xf:group>"))
    (xi2-parse
     (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:a='urn:intel-fe-addr'><h:head><xf:model>~a<xf:instance>~a</xf:instance><xf:bind id='street' nodeset='a:street' required='true()'/><xf:bind id='postcode' nodeset='a:postcode'/><xf:bind id='city' nodeset='a:city' required='true()'/></xf:model></h:head><h:body>~a</h:body></h:html>"
             +fe2-schema+ instance
             (if nested (format nil "<xf:group><xf:label>Form</xf:label>~a</xf:group>" body) body)))))

(defparameter +fe3-live-steps+
  ;; (BIND VALUE INSTANCE-AFTER ((CONTROL VALIDITY HINT VALUE) …) SUBMITTABLE)
  '((nil nil
     "<a:address country='AU'><a:street/><a:postcode/><a:city/></a:address>"
     (("streetIn" "pending" "still needs: street" "")
      ("postcodeIn" "pending" "still needs: integer" "")
      ("cityIn" "pending" "still needs: city" ""))
     nil)
    ("street" "1 Main"
     "<a:address country='AU'><a:street>1 Main</a:street><a:postcode/><a:city/></a:address>"
     (("streetIn" "valid" "" "1 Main")
      ("postcodeIn" "pending" "still needs: integer" "")
      ("cityIn" "pending" "still needs: city" ""))
     nil)
    ("postcode" "x"
     "<a:address country='AU'><a:street>1 Main</a:street><a:postcode>x</a:postcode><a:city/></a:address>"
     (("streetIn" "valid" "" "1 Main")
      ("postcodeIn" "invalid" "" "x")
      ("cityIn" "pending" "still needs: city" ""))
     nil)
    ("postcode" "7000"
     "<a:address country='AU'><a:street>1 Main</a:street><a:postcode>7000</a:postcode><a:city/></a:address>"
     (("streetIn" "valid" "" "1 Main")
      ("postcodeIn" "valid" "" "7000")
      ("cityIn" "pending" "still needs: city" ""))
     nil)
    ("city" "Hobart"
     "<a:address country='AU'><a:street>1 Main</a:street><a:postcode>7000</a:postcode><a:city>Hobart</a:city></a:address>"
     (("streetIn" "valid" "" "1 Main")
      ("postcodeIn" "valid" "" "7000")
      ("cityIn" "valid" "" "Hobart"))
     t)
    ("street" ""
     "<a:address country='AU'><a:street/><a:postcode>7000</a:postcode><a:city>Hobart</a:city></a:address>"
     (("streetIn" "pending" "still needs: street" "")
      ("postcodeIn" "valid" "" "7000")
      ("cityIn" "valid" "" "Hobart"))
     nil))
  "Use 1's edits: the bind edited and its new value (NIL: as loaded), the
   instance after it, each input's state written from the schema — street
   and city required, postcode an integer — and whether the form may be
   submitted.")

(defun fe3-projection (fm &optional keys)
  "FM's per-control state as (KEY VALIDITY HINT VALUE), of KEYS only when
   given; a group shows no value."
  (loop for s in (xf:control-states fm)
        when (or (null keys) (member (getf s :key) keys :test #'equal))
          collect (list (getf s :key) (xf:validity-name (getf s :validity)) (getf s :hint)
                        (if (equal (getf s :ui) "control") (getf s :value) ""))))

(defun fe3-live-cells (where nested)
  (let* ((fm (handler-case (xf:make-form-model (fe3-address-form (third (first +fe3-live-steps+)) :nested nested))
               (error (e) (check (format nil "fe3 ~alive: the form loads (raised: ~a)" where e) t nil) nil)))
         (judgement (and fm (cdr (first (xf::fm-model-judgements (first (xf::form-model-models fm)))))))
         (lines (and fm (xf:control-state-lines fm)))
         (swift-cases '())
         (keys '("streetIn" "postcodeIn" "cityIn")))
    (when fm
      (loop for (bind value instance expected submittable) in +fe3-live-steps+
            for i from 0
            for step = (if bind (format nil "~a := ~s" bind value) "as loaded")
            do (let ((expected expected) (instance instance) (submittable submittable) (step step))
                 (when bind
                   (handler-case (progn (xf:form-model-set-value fm value bind)
                                        (setf lines (append lines (xf:feed-batch-lines fm (car (last (xf:form-model-changes fm)))))))
                     (error (e) (check (format nil "fe3 ~alive ~a: the edit (raised: ~a)" where step e) t nil))))
                 (push (cons (format nil "s~d" i) lines) swift-cases)
                 (xi2-check (format nil "fe3 ~alive ~a: each field's validity, hint and value as written" where step)
                            expected (lambda () (fe3-projection fm keys)))
                 (xi2-check (format nil "fe3 ~alive ~a: equal to a fresh judgement of the same instance" where step)
                            t (lambda () (equal (fe3-projection fm)
                                                (fe3-projection (xf:make-form-model (fe3-address-form instance :nested nested))))))
                 (xi2-check (format nil "fe3 ~alive ~a: the form is ~:[not ~;~]submittable" where step submittable)
                            submittable (lambda () (xf:form-submittable-p fm)))
                 (xi2-check (format nil "fe3 ~alive ~a: the HTML page's classes" where step)
                            (mapcar (lambda (e) (concatenate 'string "xforms-" (second e))) expected)
                            (lambda () (let ((html (xi2-parse (xf:emit-html (xf:compile-form (fe3-address-form instance :nested nested))
                                                                            :states (xf:control-states-document fm)))))
                                         (loop for k in keys
                                               collect (first (fe1-html-control html k))))))))
      (xi2-check (format nil "fe3 ~alive: one judgement throughout, each value edit told to it (xsd:rejudge), none judged afresh" where)
                 t (lambda () (eq judgement (cdr (first (xf::fm-model-judgements (first (xf::form-model-models fm))))))))
      ;; the SwiftUI target decodes the snapshot and every batch to the same states
      ;; each skipped by name where this host has no swiftc (intel-gh H1, 2026-10-22)
      (let* ((absent (fe1-absent "swiftc"))
             (out (unless absent
                    (handler-case (fe1-swift-decode (xf:emit-swiftui (xf:compile-form (fe3-address-form (third (first +fe3-live-steps+)) :nested nested))
                                                                     :type-prefix "Fl")
                                                    (reverse swift-cases) :driver +fe2-swift-driver+)
                      (error (e) (list (format nil "raised: ~a" e)))))))
        (loop for (bind value nil expected) in +fe3-live-steps+
              for i from 0
              do (let ((step (if bind (format nil "~a := ~s" bind value) "as loaded")) (i i) (expected expected))
                   (host-check absent (format nil "fe3 ~alive ~a: SwiftUI decodes the model's feed to the same states" where step)
                               (loop for (k v h val) in expected
                                     collect (format nil "s~d|~a|~a|~a|~a" i k (fe2-swift-validity v) h val))
                               (lambda () (loop for k in keys
                                                collect (find-if (lambda (l) (eql 0 (search (format nil "s~d|~a|" i k) l))) out))))))))))

;;; ── 2. a multi-page form saved half done ─────────────────────────────

(defparameter +fe3-app-schema+
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema' targetNamespace='urn:intel-fe-app' elementFormDefault='qualified'>
     <xs:element name='application'><xs:complexType><xs:sequence>
       <xs:element name='person'><xs:complexType><xs:sequence>
         <xs:element name='name' type='xs:string'/>
         <xs:element name='email' type='xs:string'/>
       </xs:sequence></xs:complexType></xs:element>
       <xs:element name='address'><xs:complexType><xs:sequence>
         <xs:element name='street' type='xs:string'/>
         <xs:element name='postcode' type='xs:integer'/>
         <xs:element name='city' type='xs:string'/>
       </xs:sequence></xs:complexType></xs:element>
     </xs:sequence></xs:complexType></xs:element>
   </xs:schema>"
  "Use 2's schema: an application of two pages, a person and an address.")

(defparameter +fe3-half-done+
  "<p:application xmlns:p='urn:intel-fe-app'><p:person><p:name>Ann</p:name><p:email>ann@example.org</p:email></p:person><p:address><p:street>1 Main</p:street><p:postcode>x</p:postcode><p:city/></p:address></p:application>"
  "Page 1 done; page 2 half done: a postcode its type refuses, the required
   city not yet filled.")

(defun fe3-app-form (instance &key nested)
  "The two-page application over INSTANCE: page 1 a group on the person,
   page 2 on the address; name and city required; a submit."
  (let ((body "<xf:group id='page1' ref='p:person'><xf:label>About you</xf:label><xf:input id='nameIn' bind='name'><xf:label>Name</xf:label></xf:input><xf:input id='emailIn' ref='p:email'><xf:label>Email</xf:label></xf:input></xf:group><xf:group id='page2' ref='p:address'><xf:label>Address</xf:label><xf:input id='streetIn' ref='p:street'><xf:label>Street</xf:label></xf:input><xf:input id='postcodeIn' bind='postcode'><xf:label>Postcode</xf:label></xf:input><xf:input id='cityIn' bind='city'><xf:label>City</xf:label></xf:input></xf:group><xf:submit id='send' submission='s'><xf:label>Send</xf:label></xf:submit>"))
    (xi2-parse
     (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:p='urn:intel-fe-app'><h:head><xf:model>~a<xf:instance>~a</xf:instance><xf:bind id='name' nodeset='p:person/p:name' required='true()'/><xf:bind id='postcode' nodeset='p:address/p:postcode'/><xf:bind id='city' nodeset='p:address/p:city' required='true()'/><xf:submission id='s'/></xf:model></h:head><h:body>~a</h:body></h:html>"
             +fe3-app-schema+ instance
             (if nested (format nil "<xf:group><xf:label>Application</xf:label>~a</xf:group>" body) body)))))

(defun fe3-page (fm key)
  (let ((s (find key (xf:control-states fm) :key (lambda (s) (getf s :key)) :test #'equal)))
    (and s (xf:validity-name (xf:subtree-validity fm (getf s :node))))))

(defun fe3-report (fm)
  "The draft report without its instance texts: (VIOLATIONS PENDING
   SUBMITTABLE PAGE1 PAGE2)."
  (let ((r (xf:draft-report fm)))
    (list (getf r :violations) (getf r :pending) (getf r :submittable) (fe3-page fm "page1") (fe3-page fm "page2"))))

(defparameter +fe3-draft-steps+
  ;; (BIND VALUE (VIOLATIONS PENDING SUBMITTABLE PAGE1 PAGE2))
  '((nil nil (("/application/address/postcode") ("/application/address/city") nil "valid" "invalid"))
    ("postcode" "7000" (() ("/application/address/city") nil "valid" "pending"))
    ("city" "Hobart" (() () t "valid" "valid")))
  "Use 2's steps: saved half done — the violation reported, the pending city
   listed, not submittable, page 1 valid alone, page 2 invalid — then the
   postcode corrected (pending only: still not submittable), then the city
   filled.")

(defun fe3-draft-cells (where nested)
  (let ((fm (handler-case (xf:make-form-model (fe3-app-form +fe3-half-done+ :nested nested))
              (error (e) (check (format nil "fe3 ~adraft: the form loads (raised: ~a)" where e) t nil) nil))))
    (when fm
      ;; saved half done, and reloaded from the save
      (let* ((saved (handler-case (xf:draft-report fm) (error (e) (list :error (princ-to-string e)))))
             (texts (getf saved :instances)))
        (xi2-check (format nil "fe3 ~adraft: the half-done instance is saved whatever its state (one instance text)" where)
                   1 (lambda () (length texts)))
        (xi2-check (format nil "fe3 ~adraft: reloaded from the save, every control is in the state it was saved in" where)
                   t (lambda () (equal (fe3-projection fm)
                                       (fe3-projection (xf:make-form-model (fe3-app-form (first texts) :nested nested))))))
        (xi2-check (format nil "fe3 ~adraft: reloaded from the save, the same report" where)
                   (fe3-report fm)
                   (lambda () (fe3-report (xf:make-form-model (fe3-app-form (first texts) :nested nested))))))
      (loop for (bind value expected) in +fe3-draft-steps+
            for step = (if bind (format nil "~a := ~s" bind value) "saved half done")
            do (let ((expected expected) (step step) (submittable (third expected)))
                 (when bind
                   (handler-case (xf:form-model-set-value fm value bind)
                     (error (e) (check (format nil "fe3 ~adraft ~a: the edit (raised: ~a)" where step e) t nil))))
                 (xi2-check (format nil "fe3 ~adraft ~a: violations reported, pending listed, submittable, each page alone" where step)
                            expected (lambda () (fe3-report fm)))
                 ;; submission refuses while anything is pending, in each target
                 (xi2-check (format nil "fe3 ~adraft ~a: AppKit's submit key and HTML's submit button say the same" where step)
                            (list submittable (if submittable "" "disabled"))
                            (lambda ()
                              (let ((ir (xf:compile-form (fe3-app-form +fe3-half-done+ :nested nested))))
                                (list (cdr (assoc "sendSubmittable"
                                                  (xf:appkit-state-values fm (xi2-parse (xf:emit-appkit ir :output :manifest :class-prefix "Fd")))
                                                  :test #'equal))
                                      (fe1-html-submit (xi2-parse (xf:emit-html ir :states (xf:control-states-document fm))))))))))
      (xi2-check (format nil "fe3 ~adraft: the postcode, invalid then corrected, was kept as written throughout" where)
                 "7000" (lambda () (fourth (find "postcodeIn" (fe3-projection fm) :key #'first :test #'equal)))))))

;;; ── 3. a fragment checked "valid so far" ─────────────────────────────

(defparameter +fe3-fragments+
  ;; (LABEL FRAGMENT (VERDICT COMPLETE-WITH VIOLATIONS))
  '(("street only: pending; it would be completed by postcode, city"
     "<a:address xmlns:a='urn:intel-fe-addr' country='AU'><a:street>1 Main</a:street></a:address>"
     (:pending (("/address" :needs ("postcode" "city") :assumed ())) ()))
    ("a city before any postcode, no country: pending; @country needed, postcode assumed before the city"
     "<a:address xmlns:a='urn:intel-fe-addr'><a:street>1 Main</a:street><a:city>Hobart</a:city></a:address>"
     (:pending (("/address" :needs ("@country") :assumed ("postcode"))
                ("/address/city" :needs () :assumed ("postcode")))
      ()))
    ("a postcode its type refuses: violated, nothing completes it"
     "<a:address xmlns:a='urn:intel-fe-addr' country='AU'><a:street>1 Main</a:street><a:postcode>x</a:postcode><a:city>Hobart</a:city></a:address>"
     (:violated () (("/address/postcode" "XTTE1510"))))
    ("complete: valid, nothing to add"
     "<a:address xmlns:a='urn:intel-fe-addr' country='AU'><a:street>1 Main</a:street><a:postcode>7000</a:postcode><a:city>Hobart</a:city></a:address>"
     (:valid () ())))
  "Use 3's fragments and the answer written from +FE2-SCHEMA+: the verdict,
   what would complete each unit (its completion set, and what a recovery
   assumed), the violations. XTTE1510 is the code the tree validator's own
   complaint carries (the backlog: a finding is validate-instance's
   complaint word for word).")

(defvar *fe3-schema* nil "+FE2-SCHEMA+ as vocabularies, once.")

(defun fe3-fragment-answer (fragment envelope)
  "FRAGMENT's answer from XF:VALID-SO-FAR: the fragment as its own document,
   or inside a message ENVELOPE (never its document's root)."
  (unless *fe3-schema*
    (setf *fe3-schema* (list (xf:schema-vocabulary (nav:document-element (xi2-parse +fe2-schema+))))))
  (let* ((doc (xi2-parse (if envelope
                             (format nil "<env:message xmlns:env='urn:intel-fe-env'><env:head/><env:body>~a</env:body></env:message>" fragment)
                             fragment)))
         (node (first (xi2-strings "//*[local-name() = 'address']" doc)))
         (answer (xf:valid-so-far node *fe3-schema*)))
    (list (getf answer :verdict) (getf answer :complete-with) (getf answer :violations))))

(defun fe3-fragment-cells ()
  (loop for (label fragment expected) in +fe3-fragments+
        do (dolist (envelope '(nil t))
             (let ((fragment fragment) (envelope envelope))
               (xi2-check (format nil "fe3 ~afragment: ~a" (if envelope "nested (inside an envelope): " "") label)
                          expected (lambda () (fe3-fragment-answer fragment envelope)))))))

(defun test-xquery-reader-fe3-three-uses ()
  "intel-fe E3 (2026-10-22): the three uses of form partial validation end
   to end — live editing, a multi-page form saved half done, a fragment
   checked \"valid so far\"."
  (format t "~%--- FE3: the three uses, end to end (form partial validation) ---~%")
  (dolist (nested '(nil t))
    (let ((where (if nested "nested: " "")))
      (fe3-live-cells where nested)
      (fe3-draft-cells where nested)))
  (fe3-fragment-cells))
