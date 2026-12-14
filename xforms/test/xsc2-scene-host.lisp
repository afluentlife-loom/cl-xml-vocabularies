;;;; xforms/test/xsc2-scene-host.lisp — XSC2 (internal record of 2026-11-14, 2026-11-14): an
;;;; SVG-hosted form split along XE2 (David: "compiler splits it") — bound host
;;;; attributes into the IR as host bindings with their reads, static markup
;;;; into the default scene substrate — and the authored scene rendered from
;;;; the two. Every XPath boolean read as (EQ … :TRUE); a planted
;;;; falsification per family.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xsc2-svg+ "http://www.w3.org/2000/svg")

(defun xsc2-source ()
  (uiop:read-file-string
   (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "../docs/investigations/plan-0235/node-graph-scene.xml")))

(defun xsc2-x (expr item)
  (xeval:evaluate-xpath expr :environment (xeval:make-environment :context-item item)))

(defun xsc2-valid-p (grammar-path text)
  (and (cl-xml-vocabularies/relaxng:validate
        (cl-xml-vocabularies/relaxng::compile-compact (uiop:read-file-string grammar-path))
        (first (xf::element-children (xsc1-parse text))))
       t))

(defun xsc2-signature (name attrs)
  "An element as NAME and its attributes, sorted: what the split must keep."
  (format nil "~a~{ ~a~}" name (sort (mapcar (lambda (a) (format nil "~a=~a" (car a) (cdr a))) attrs) #'string<)))

(defun xsc2-source-signatures (source)
  "Every SVG element of SOURCE as its signature, s: attributes but the
   gestures left out (none other is the author's markup)."
  (let ((doc (xsc1-parse source)) (out '()))
    (labels ((walk (n)
               (when (eq (nav:node-type n) :element)
                 (when (equal (nav:namespace-uri n) +xsc2-svg+)
                   (push (xsc2-signature (nav:local-name n) (xf::substrate-static-attributes n)) out))
                 (mapc #'walk (nav:child-nodes n)))))
      (mapc #'walk (nav:child-nodes doc)))
    (sort out #'string<)))

(defun xsc2-recomposed-signatures (substrate ir)
  "Every SVG element of SUBSTRATE as its signature, its s:host's AVTs put
   back from the IR as written ({expr} between literals)."
  (let ((hosts (make-hash-table :test #'equal)) (out '()))
    (dolist (h (xf::ir-descendants (first (xf::element-children ir))))
      (when (string= (xf::ir-name h) "host")
        (setf (gethash (xf::attr h "key") hosts)
              (loop for avt in (xf::named-children h "avt")
                    collect (cons (xf::attr avt "name")
                                  (format nil "~{~a~}"
                                          (loop for part in (xf::element-children avt)
                                                collect (if (string= (xf::ir-name part) "literal")
                                                            (xf::attr part "text")
                                                            (format nil "{~a}" (xf::attr part "expr"))))))))))
    (labels ((walk (n)
               (when (eq (nav:node-type n) :element)
                 (when (equal (nav:namespace-uri n) +xsc2-svg+)
                   (push (xsc2-signature (nav:local-name n)
                                         (append (xf::substrate-static-attributes n)
                                                 (gethash (xf::attr n "host" xf:+scene-namespace-uri+) hosts)))
                         out))
                 (mapc #'walk (nav:child-nodes n)))))
      (mapc #'walk (nav:child-nodes substrate)))
    (sort out #'string<)))

(defun xsc2-run (&key substrate-text)
  "The node graph: (FM PRODUCER IR SUBSTRATE-TEXT)."
  (let* ((source (xsc2-source))
         (substrate-text (or substrate-text (xf:scene-substrate-to-string (xsc1-parse source))))
         (fm (xf:make-form-model (xsc1-parse source))))
    (list fm (xf:make-scene-producer fm :substrate (xsc1-parse substrate-text))
          (xf:compile-form (xsc1-parse source)) substrate-text)))

(defun test-xquery-reader-xsc2-scene-host ()
  "XSC2 (internal record of 2026-11-14): the split, the recomposition, the authored scene, an
   integrator's substrate."
  (format t "~%--- XSC2: SVG-hosted forms, split and rendered (internal record of 2026-11-14) ---~%")
  (destructuring-bind (fm producer ir substrate-text) (xsc2-run)
    ;; H1: the compiler's half
    (check "xsc2 H1: the node graph's 8 AVTs are 8 avt elements on 4 host bindings"
           '(4 8) (list (xsc2-x "count(//host)" ir) (xsc2-x "count(//avt)" ir)) :test #'equal)
    (check "xsc2 H1: the a→b edge's x1 reads the layout's x and the system's name"
           t (and (eq :true (xsc2-x "exists(//host[@element = 'line']/avt[@name = 'x1']//read[@p = 'layout#/Q{}layout/Q{}pos/@Q{}x'])" ir))
                  (eq :true (xsc2-x "exists(//host[@element = 'line']/avt[@name = 'x1']//read[@p = 'graph#/Q{}graph/Q{}system/@Q{}name'])" ir))))
    (check "xsc2 H1: no SVG element reaches the IR (XE2: no geometry in the IR)"
           0 (xsc2-x (format nil "count(//*[namespace-uri() = '~a'])" +xsc2-svg+) ir))
    (check "xsc2 H1: the IR is valid against compiled-form.rnc"
           t (xsc2-valid-p (xf:compiled-form-grammar-path) (xf:compile-form-to-string (xsc1-parse (xsc2-source)))))
    ;; H2: the substrate's half, and the two recompose to the source
    (check "xsc2 H2: the default substrate is valid against substrate.rnc (target scene)"
           t (xsc2-valid-p (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "xsl/substrate.rnc") substrate-text))
    (check "xsc2 H2: the substrate holds no XForms element and no AVT"
           t (eq :true (xsc2-x "empty(//*[namespace-uri() = 'http://www.w3.org/2002/xforms']) and empty(//@*[contains(., '{')])"
                               (xsc1-parse substrate-text))))
    (check "xsc2 H2: substrate + host bindings recompose the source's SVG elements and attributes exactly"
           (xsc2-source-signatures (xsc2-source))
           (xsc2-recomposed-signatures (xsc1-parse substrate-text) ir) :test #'equal)
    (check "xsc2 H2 (planted): a substrate with one attribute dropped does not recompose"
           nil (equal (xsc2-source-signatures (xsc2-source))
                      (xsc2-recomposed-signatures (xsc1-parse (cl-ppcre:regex-replace " rx=\"6\"" substrate-text "")) ir)))
    ;; H3: the authored scene
    (let* ((first (xf:scene-first-frame producer))
           (svg (let ((player (xsc1-player))) (xsc1-apply player first) (xsc1-parse (xsc1-svg player)))))
      (check "xsc2 H3: the first frame is valid and canonical"
             t (and (xsc1-valid-p first) (xsc1-canonical-p first)))
      (check "xsc2 H3: node b's glyph is at translate(240 120); the a→b edge runs x1 160 to x2 240"
             '("translate(240 120)" "160" "240")
             (list (xsc2-x "string(//*[@Q{http://afluentlife.com/ns/ui-scene}id = 'nodes~i3~e1']/@transform)" svg)
                   (xsc2-x "string(//*[@Q{http://afluentlife.com/ns/ui-scene}id = 'edges~i1~e1']/@x1)" svg)
                   (xsc2-x "string(//*[@Q{http://afluentlife.com/ns/ui-scene}id = 'edges~i1~e1']/@x2)" svg))
             :test #'equal)
      (check "xsc2 H3: a node's label is its output's value inside the substrate's text"
             '("a" "b")
             (list (xsc2-x "string(//*[@Q{http://afluentlife.com/ns/ui-scene}id = 'nodes~i2~e3'])" svg)
                   (xsc2-x "string(//*[@Q{http://afluentlife.com/ns/ui-scene}id = 'nodes~i3~e3'])" svg))
             :test #'equal)
      (xf:with-perform (fm) (xf::write-value fm (first (xf:form-model-eval fm "instance('layout')/pos[@of = 'b']/@x")) "300"))
      (check "xsc2 H3: b's x set to 300 moves exactly b's transform and the edge's x2"
             (xsc1-sorted '(("set" "edges~i1~e1") ("set" "nodes~i3~e1")))
             (xsc1-sorted (xsc1-ops (xf:scene-next-frame producer))) :test #'equal)
      (check "xsc2 H3 (planted): a wrong position is refused"
             nil (equal "translate(999 120)"
                        (xsc2-x "string(//*[@Q{http://afluentlife.com/ns/ui-scene}id = 'nodes~i3~e1']/@transform)" svg))))
    ;; H4: an integrator's substrate restyles without a recompile
    (let* ((restyled (cl-ppcre:regex-replace-all " rx=\"6\"" substrate-text " rx=\"12\""))
           (other (second (xsc2-run :substrate-text restyled)))
           (mine (second (xsc2-run))))
      (xf:scene-first-frame mine) (xf:scene-first-frame other)
      (check "xsc2 H4: an integrator's substrate changes exactly the two rects' rx; the IR is the same document"
             '((:set "nodes~i2~e2" "rx" "12") (:set "nodes~i3~e2" "rx" "12"))
             (xf::scene-diff (xf::scene-producer-scene mine) (xf::scene-producer-scene other)) :test #'equal))))
