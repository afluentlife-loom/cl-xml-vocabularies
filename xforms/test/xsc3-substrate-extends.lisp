;;;; xforms/test/xsc3-substrate-extends.lisp — XSC3 (internal record of 2026-11-14, 2026-11-14):
;;;; scene substrates that extend. The fixtures are written at test time into
;;;; a fresh directory — the compiler's default for the node graph, an
;;;; override of the nodes glyph, a three-document chain, a two-document
;;;; cycle — so the default is always what the compiler writes now.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xsc3-svg-ns+
  "xmlns:svg='http://www.w3.org/2000/svg' xmlns:s='http://afluentlife.com/ns/ui-scene'")

(defparameter +xsc3-nodes-fragment+
  "<fragment for='nodes'><svg:g s:drag='move-node' s:tap='select-node' s:host='h2'><svg:rect width='120' height='36' rx='12' s:host='h3'/><svg:rect class='accent' width='120' height='4'/><svg:text x='60' y='23' text-anchor='middle'><s:slot key='name'/></svg:text><svg:circle class='port out' cx='120' cy='18' r='5' s:connect='add-dep'/><svg:circle class='port in' cx='0' cy='18' r='5' s:accept='add-dep'/><svg:text class='badge' x='114' y='-4' s:host='h4'><s:slot key='output'/></svg:text></svg:g></fragment>"
  "B's override: the node glyph with rx 12 and an accent bar.")

(defparameter +xsc3-root-fragment+
  "<fragment><svg:svg><svg:rect class='paper' width='1000' height='800'/><svg:g s:viewport='pan-zoom'><s:slot key='edges'/><s:slot key='nodes'/></svg:g><s:slot key='delete-selected'/></svg:svg></fragment>"
  "A's override: the root with a paper rect behind everything.")

(defun xsc3-write (dir name text)
  (with-open-file (o (merge-pathnames name dir) :direction :output :if-exists :supersede)
    (write-string text o))
  (merge-pathnames name dir))

(defun xsc3-substrate (extends &rest fragments)
  (format nil "<substrate ~a target='scene'~@[ extends='~a'~]>~{~a~}</substrate>" +xsc3-svg-ns+ extends fragments))

(defun xsc3-fixtures ()
  "A fresh directory holding default.xml (the compiler's), b.xml (extends
   default, the nodes glyph), a.xml (extends b, the root), and c1/c2 (a
   cycle). Its pathname."
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "xsc3-~36r/" (random (expt 36 8) (make-random-state t)))
                               (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (xsc3-write dir "default.xml" (xf:scene-substrate-to-string (xsc1-parse (xsc2-source))))
    (xsc3-write dir "b.xml" (xsc3-substrate "default.xml" +xsc3-nodes-fragment+))
    (xsc3-write dir "a.xml" (xsc3-substrate "b.xml" +xsc3-root-fragment+))
    (xsc3-write dir "c1.xml" (xsc3-substrate "c2.xml"))
    (xsc3-write dir "c2.xml" (xsc3-substrate "c1.xml"))
    dir))

(defun xsc3-scene (substrate)
  "The node graph's authored scene under SUBSTRATE (a document or a chain)."
  (let ((p (xf:make-scene-producer (xf:make-form-model (xsc1-parse (xsc2-source))) :substrate substrate)))
    (xf:scene-first-frame p)
    (xf::scene-producer-scene p)))

(defun xsc3-ids (ops)
  (remove-duplicates (mapcar (lambda (o) (if (eq (first o) :insert) (first (second o)) (second o))) ops)
                     :test #'string=))

(defun test-xquery-reader-xsc3-substrate-extends ()
  "XSC3 (internal record of 2026-11-14): the merge rule, chains, cycles, validity."
  (format t "~%--- XSC3: scene substrates that extend (internal record of 2026-11-14) ---~%")
  (let* ((dir (xsc3-fixtures))
         (base (xsc3-scene (xf:load-scene-substrate (merge-pathnames "default.xml" dir))))
         (b (xsc3-scene (xf:load-scene-substrate (merge-pathnames "b.xml" dir))))
         (a (xsc3-scene (xf:load-scene-substrate (merge-pathnames "a.xml" dir))))
         (grammar (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "xsl/substrate.rnc")))
    ;; H3: each document valid on its own
    (dolist (f '("default.xml" "b.xml" "a.xml"))
      (check (format nil "xsc3 H3: ~a is a valid substrate on its own" f)
             t (xsc2-valid-p grammar (uiop:read-file-string (merge-pathnames f dir)))))
    (check "xsc3 H2: the chain a → b → default loads nearest first, three documents"
           3 (length (xf:load-scene-substrate (merge-pathnames "a.xml" dir))))
    ;; H1: b overrides the nodes glyph only
    (let ((ids (xsc3-ids (xf::scene-diff base b))))
      (check "xsc3 H1: b changes the scene only inside the nodes glyphs (nodes~iN~eM)"
             t (and ids (every (lambda (id) (and (cl-ppcre:scan "^nodes~i[0-9]+~e[0-9]+$" id) t)) ids)))
      (check "xsc3 H1: b's glyph has rx 12 and the accent bar; the edges are the default's"
             '("12" "accent" t)
             (list (cdr (assoc "rx" (fourth (find "nodes~i2~e2" b :key #'first :test #'string=)) :test #'string=))
                   (cdr (assoc "class" (fourth (find "nodes~i2~e3" b :key #'first :test #'string=)) :test #'string=))
                   (equal (find "edges~i1~e1" b :key #'first :test #'string=)
                          (find "edges~i1~e1" base :key #'first :test #'string=)))
             :test #'equal))
    (check "xsc3 H1 (planted): the default against itself changes nothing, so the rule is not vacuous"
           nil (xf::scene-diff base base))
    ;; H2: a's root over b's nodes over the default's edges
    (check "xsc3 H2: a renders its own root (the paper), b's nodes glyph (the accent), the default's edge"
           '("paper" "accent" t)
           (list (cdr (assoc "class" (fourth (find "scene~e1" a :key #'first :test #'string=)) :test #'string=))
                 (cdr (assoc "class" (fourth (find "nodes~i2~e3" a :key #'first :test #'string=)) :test #'string=))
                 (equal (find "edges~i1~e1" a :key #'first :test #'string=)
                        (find "edges~i1~e1" base :key #'first :test #'string=)))
           :test #'equal)
    (check "xsc3 H2: a cycle is refused by scene-substrate-cycle, naming both files"
           '(t t)
           (handler-case (progn (xf:load-scene-substrate (merge-pathnames "c1.xml" dir)) '(nil nil))
             (xf:scene-substrate-cycle (c)
               (let ((chain (xf:scene-substrate-cycle-chain c)))
                 (list (and (some (lambda (f) (search "c1.xml" f)) chain) t)
                       (and (some (lambda (f) (search "c2.xml" f)) chain) t)))))
           :test #'equal)
    (uiop:delete-directory-tree dir :validate t)))
