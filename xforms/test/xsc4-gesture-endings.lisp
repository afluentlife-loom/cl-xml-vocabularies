;;;; xforms/test/xsc4-gesture-endings.lisp — XSC4 (internal record of 2026-11-14, 2026-11-14): a
;;;; player's finished gesture runs the XForms action its s:ending names,
;;;; with the gesture's result as event context; a session of gestures
;;;; replays byte for byte (internal record of 2026-10-26's directive, for gestures).

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xsc4-events (&rest body)
  (format nil "<events xmlns='http://afluentlife.com/ns/ui-scene' after-revision='0'>~{~a~}</events>" body))

(defparameter +xsc4-session+
  (list
   ;; drag node b's glyph to (300, 120)
   (xsc4-events "<gesture ending='move-node' target='nodes~i3~e1'><with name='s:item' ref='nodes~i3'/><with name='s:x' value='300'/><with name='s:y' value='120'/></gesture>")
   ;; connect b's out port to a's in port: b depends on a
   (xsc4-events "<gesture ending='add-dep' target='nodes~i3~e4'><with name='s:from' ref='nodes~i3~e4'/><with name='s:to' ref='nodes~i2~e5'/></gesture>")
   ;; tap node a
   (xsc4-events "<gesture ending='select-node' target='nodes~i2~e1'><with name='s:item' ref='nodes~i2'/></gesture>"))
  "A session: three gestures on the node graph.")

(defun xsc4-run (session)
  "SESSION's events documents on a fresh node graph: the first frame, then
   the frame answering each document."
  (let* ((source (xsc2-source))
         (fm (xf:make-form-model (xsc1-parse source)))
         (p (xf:make-scene-producer fm :substrate (xsc1-parse (xf:scene-substrate-to-string (xsc1-parse source))))))
    (values (cons (xf:scene-first-frame p)
                  (mapcar (lambda (events) (xf:scene-handle-events p events)) session))
            fm p)))

(defun test-xquery-reader-xsc4-gesture-endings ()
  "XSC4 (internal record of 2026-11-14): the IR's endings, gestures as events, replay, refusal."
  (format t "~%--- XSC4: gesture endings (internal record of 2026-11-14) ---~%")
  ;; H1: endings in the IR
  (let ((ir (xf:compile-form (xsc1-parse (xsc2-source)))))
    (check "xsc4 H1: the node graph's three ending actions carry `ending' in the IR"
           '("add-dep" "move-node" "select-node")
           (sort (let ((v (xsc2-x "//action/@ending ! string()" ir))) (if (listp v) (copy-list v) (list v))) #'string<)
           :test #'equal)
    (check "xsc4 H1: the IR stays valid" t
           (xsc2-valid-p (xf:compiled-form-grammar-path) (xf:compile-form-to-string (xsc1-parse (xsc2-source))))))
  ;; H3: the fixtures are events documents
  (check "xsc4 H3: every events document of the session is valid against scene-delta.rnc"
         t (every #'xsc1-valid-p +xsc4-session+))
  ;; H2: each gesture runs exactly its action
  (multiple-value-bind (frames fm) (xsc4-run +xsc4-session+)
    (destructuring-bind (first drag connect tap) frames
      (declare (ignore first))
      (check "xsc4 H2: the drag sets layout b to x 300, y 120"
             '("300" "120")
             (list (xf:form-model-string fm "string(instance('layout')/pos[@of = 'b']/@x)")
                   (xf:form-model-string fm "string(instance('layout')/pos[@of = 'b']/@y)"))
             :test #'equal)
      (check "xsc4 H2: the drag's frame is exactly b's transform and the edge's x2 (as writing the instance did)"
             (xsc1-sorted '(("set" "edges~i1~e1") ("set" "nodes~i3~e1")))
             (xsc1-sorted (xsc1-ops drag)) :test #'equal)
      (check "xsc4 H2: the connect inserts a dep a under b"
             "a" (xf:form-model-string fm "string(instance('graph')/system[@name = 'b']/dep)"))
      (check "xsc4 H2: the connect's frame inserts one edge item with its line, and sets b's badge"
             t (let ((ops (xsc1-ops connect)))
                 (and (= 2 (count "insert" ops :key #'first :test #'string=))
                      (find-if (lambda (o) (and (string= (first o) "insert") (cl-ppcre:scan "^edges~i[0-9]+$" (second o)))) ops)
                      (find-if (lambda (o) (and (string= (first o) "insert") (cl-ppcre:scan "^edges~i[0-9]+~e1$" (second o)))) ops)
                      t)))
      (check "xsc4 H2: the tap selects a, and its frame sets a's rect class only"
             '("a" (("set" "nodes~i2~e2")))
             (list (xf:form-model-string fm "string(instance('sel')/item)") (xsc1-ops tap))
             :test #'equal)))
  ;; H3: replay
  (check "xsc4 H3: the session replayed on a fresh form gives the same frames, byte for byte"
         (xsc4-run +xsc4-session+) (xsc4-run +xsc4-session+) :test #'equal)
  (check "xsc4 H3 (planted): a different session does not replay to the same frames"
         nil (equal (xsc4-run +xsc4-session+) (xsc4-run (reverse +xsc4-session+))))
  ;; H3: refusal, all or nothing
  (multiple-value-bind (frames fm p) (xsc4-run '())
    (declare (ignore frames))
    (let ((before (xf:form-model-string fm "string(instance('layout')/pos[@of = 'b']/@x)")))
      (check "xsc4 H3: an unknown ending is refused by scene-event-refused, and the earlier move in the same document is not applied"
             (list t before)
             (list (handler-case
                       (progn (xf:scene-handle-events
                               p (xsc4-events "<gesture ending='move-node'><with name='s:item' ref='nodes~i3'/><with name='s:x' value='999'/><with name='s:y' value='0'/></gesture>"
                                              "<gesture ending='no-such-gesture'/>"))
                              nil)
                     (xf:scene-event-refused () t))
                   (xf:form-model-string fm "string(instance('layout')/pos[@of = 'b']/@x)"))
             :test #'equal)
      (check "xsc4 H4: a drag missing s:y (which move-node reads) is refused, and the form lives on (no fatal binding exception)"
             (list t before "a")
             (list (handler-case (progn (xf:scene-handle-events p (xsc4-events "<gesture ending='move-node'><with name='s:item' ref='nodes~i3'/><with name='s:x' value='5'/></gesture>")) nil)
                     (xf:scene-event-refused () t))
                   (xf:form-model-string fm "string(instance('layout')/pos[@of = 'b']/@x)")
                   (progn (xf:scene-handle-events p (xsc4-events "<gesture ending='select-node'><with name='s:item' ref='nodes~i2'/></gesture>"))
                          (xf:form-model-string fm "string(instance('sel')/item)")))
             :test #'equal)
      (check "xsc4 H4: the event() names each ending action reads, from the IR"
             '(("add-dep" "s:from" "s:to") ("move-node" "s:item" "s:x" "s:y") ("select-node" "s:item"))
             (mapcar (lambda (ending) (cons ending (xf::action-event-names (xf::scene-ending-action fm ending))))
                     '("add-dep" "move-node" "select-node"))
             :test #'equal)
      (check "xsc4 H3: a ref to no live item is refused"
             t (handler-case (progn (xf:scene-handle-events p (xsc4-events "<gesture ending='select-node'><with name='s:item' ref='nodes~i99'/></gesture>")) nil)
                 (xf:scene-event-refused () t))))))
