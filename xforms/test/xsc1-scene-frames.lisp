;;;; xforms/test/xsc1-scene-frames.lisp — XSC1 (internal record of 2026-11-14, 2026-11-14): the
;;;; scene target's generic scene and its canonical frames
;;;; (xforms/src/form-scene.lisp; docs/backlog/xforms-scene.xhtml §4).
;;;;
;;;; The frames are the oracle Rust stage 1 compares byte for byte, so these
;;;; pins hold the RULES (identity, minimal ops, the canonical text) and the
;;;; address trace's meaning, read by a player written here, independently
;;;; of the producer: it applies frames to a tree of its own and serializes
;;;; that tree its own way. Every XPath boolean is read as (EQ … :TRUE), and
;;;; every pin family carries a planted falsification.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xsc1-s+ "http://afluentlife.com/ns/ui-scene")

(defun xsc1-parse (text) (nav:parse-xml (coerce text '(simple-array character (*)))))

(defun xsc1-true (expr item)
  "EXPR over ITEM as a Lisp boolean: the engine answers :TRUE or :FALSE."
  (eq :true (xeval:evaluate-xpath expr :environment (xeval:make-environment :context-item item))))

(defun xsc1-valid-p (text)
  (and (cl-xml-vocabularies/relaxng:validate
        (cl-xml-vocabularies/relaxng::compile-compact (uiop:read-file-string (xf:scene-delta-grammar-path)))
        (first (xf::element-children (xsc1-parse text))))
       t))

;;; ------------------------------------------------------------ a player
;;; id → (PARENT TAG ATTRS TEXT); a parent's children in order.

(defun xsc1-player () (list (make-hash-table :test #'equal) (make-hash-table :test #'equal)))

(defun xsc1-attrs (e)
  "E's attributes as (QNAME . VALUE), s:id left out, sorted."
  (sort (loop for a in (nav:attributes e)
              for uri = (nav:namespace-uri a) for local = (nav:local-name a)
              unless (and (equal uri +xsc1-s+) (string= local "id"))
                collect (cons (if (equal uri +xsc1-s+) (format nil "s:~a" local) local) (nav:string-value a)))
        #'string< :key #'car))

(defun xsc1-place (kids parent id before)
  (let ((list (remove id (gethash parent kids) :test #'string=)))
    (setf (gethash parent kids)
          (let ((p (and before (position before list :test #'string=))))
            (if p (append (subseq list 0 p) (list id) (subseq list p)) (append list (list id)))))))

(defun xsc1-apply (player text)
  (destructuring-bind (nodes kids) player
    (labels ((drop (id)
               (dolist (c (gethash id kids)) (drop c))
               (remhash id kids) (remhash id nodes)))
      (dolist (op (xf::element-children (first (xf::element-children (xsc1-parse text)))))
        (let ((name (nav:local-name op)) (id (xf::attr op "id")))
          (cond ((string= name "insert")
                 (let* ((e (first (xf::element-children op)))
                        (sid (xf::attr e "id" +xsc1-s+))
                        (parent (xf::attr op "parent")))
                   (setf (gethash sid nodes) (list parent (nav:local-name e) (xsc1-attrs e) (nav:string-value e)))
                   (when parent (xsc1-place kids parent sid (xf::attr op "before")))))
                ((string= name "remove")
                 (let ((p (first (gethash id nodes))))
                   (drop id)
                   (when p (setf (gethash p kids) (remove id (gethash p kids) :test #'string=)))))
                ((string= name "move")
                 ;; out of the old parent's children first (internal record of 2026-11-15 S1: the
                 ;; golden frames held no move, so a move that left the item
                 ;; in both parents went unseen until the Swift player's fold
                 ;; disagreed)
                 (let ((old (first (gethash id nodes))) (new (xf::attr op "parent")))
                   (when old (setf (gethash old kids) (remove id (gethash old kids) :test #'string=)))
                   (setf (first (gethash id nodes)) new)
                   (xsc1-place kids new id (xf::attr op "before"))))
                ((string= name "set")
                 (let* ((n (gethash id nodes)) (q (xf::attr op "name")) (v (xf::attr op "value")))
                   (setf (third n) (sort (if v (acons q v (remove q (third n) :key #'car :test #'string=))
                                             (remove q (third n) :key #'car :test #'string=))
                                         #'string< :key #'car))))
                ((string= name "content") (setf (fourth (gethash id nodes)) (nav:string-value op)))))))
    player))

(defun xsc1-svg (player)
  "The player's tree as SVG, children IN ORDER (frames carry `before')."
  (destructuring-bind (nodes kids) player
    (labels ((w (id)
               (destructuring-bind (parent tag attrs text) (gethash id nodes)
                 (declare (ignore parent))
                 (format nil "<~a xmlns:s='~a' s:id='~a'~{ ~a~}>~a~{~a~}</~a>" tag +xsc1-s+ id
                         (mapcar (lambda (a) (format nil "~a='~a'" (car a) (xsc1-esc (cdr a)))) attrs)
                         (xsc1-esc (or text "")) (mapcar #'w (gethash id kids)) tag))))
      (w "scene"))))

(defun xsc1-esc (s)
  (with-output-to-string (o)
    (loop for c across s do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
                              (#\' (write-string "&apos;" o)) (t (write-char c o))))))

;;; ------------------------------------------------- the canonical text check
;;; Written apart from the producer's serializer: each start tag's attribute
;;; names in codepoint order (the three xmlns first, as the form says), only
;;; double quotes, nothing between one tag's > and the next <.

(defun xsc1-canonical-p (text)
  (and ;; nothing but text runs between tags: no whitespace-only gap
       (loop for gt = (position #\> text) then (position #\> text :start (1+ gt))
             while gt
             never (let ((next (position #\< text :start (1+ gt))))
                     (and next (> next (1+ gt))
                          (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                 (subseq text (1+ gt) next)))))
       (loop with i = 0
             for lt = (position #\< text :start i)
             while lt
             do (let* ((gt (position #\> text :start lt))
                       (tag (subseq text lt (1+ gt))))
                  (unless (char= (char tag 1) #\/)
                    (let ((names (loop with j = 0
                                       for eq = (position #\= tag :start j)
                                       while eq
                                       ;; every value double-quoted, right after its =
                                       do (unless (char= (char tag (1+ eq)) #\") (return-from xsc1-canonical-p nil))
                                       collect (let ((sp (position #\Space tag :end eq :from-end t)))
                                                 (subseq tag (1+ sp) eq))
                                       do (setf j (1+ (position #\" tag :start (+ 2 eq)))))))
                      (let ((plain (remove-if (lambda (n) (or (string= n "xmlns") (and (> (length n) 6) (string= "xmlns:" n :end2 6)))) names)))
                        (unless (equal plain (sort (copy-list plain) #'string<)) (return nil)))))
                  (setf i (1+ gt)))
             finally (return t))))

;;; ------------------------------------------------------------ the forms

(defparameter +xsc1-graph+
  "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events'><h:head><xf:model>
  <xf:instance><graph xmlns=''><node name='a' x='10'/><node name='b' x='20'/></graph></xf:instance>
  <xf:instance id='proto'><p xmlns=''><node name='new' x='0'/></p></xf:instance>
  <xf:bind nodeset='node/@name' required='true()'/>
</xf:model></h:head><h:body>
  <xf:input id='title' ref='node[1]/@name'><xf:label>First</xf:label></xf:input>
  <xf:repeat id='nodes' nodeset='node'>
    <xf:input id='nm' ref='@name'><xf:label>Name</xf:label></xf:input>
    <xf:input id='px' ref='@x'><xf:label>X</xf:label></xf:input>
  </xf:repeat>
  <xf:trigger id='add'><xf:label>Add</xf:label><xf:insert ev:event='DOMActivate' nodeset='node' at='last()' position='after' origin=\"instance('proto')/node\"/></xf:trigger>
  <xf:trigger id='del'><xf:label>Delete</xf:label><xf:delete ev:event='DOMActivate' nodeset='node' at=\"index('nodes')\"/></xf:trigger>
</h:body></h:html>"
  "internal record of 2026-11-14 S2's node-graph stand-in: two nodes in a repeat, insert and delete.")

(defun xsc1-graph-run (steps)
  "STEPS ((VERB KEY [VALUE]) …) on a fresh FormModel of +XSC1-GRAPH+: the
   first frame, then one frame per step."
  (let* ((fm (xf:make-form-model (xsc1-parse +xsc1-graph+)))
         (p (xf:make-scene-producer fm)))
    (cons (xf:scene-first-frame p)
          (loop for (verb key value) in steps
                do (xf:form-controller-action fm verb key value)
                collect (xf:scene-next-frame p)))))

(defun xsc1-ops (frame)
  "FRAME's ops as (NAME ID), an insert's ID being its element's s:id."
  (loop for op in (xf::element-children (first (xf::element-children (xsc1-parse frame))))
        collect (list (nav:local-name op)
                      (if (string= (nav:local-name op) "insert")
                          (xf::attr (first (xf::element-children op)) "id" +xsc1-s+)
                          (xf::attr op "id")))))

(defun xsc1-sorted (ops)
  "OPS as a set: sorted by name, then id."
  (sort (copy-list ops) #'string< :key (lambda (o) (format nil "~a ~a" (first o) (second o)))))

(defun xsc1-address-run ()
  "The address form's trace (xforms/data/address-trace.json) through the
   producer and the player: (FRAMES . EXPECTATION-VERDICTS)."
  (let* ((form (xsc1-parse (uiop:read-file-string (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "data/address.xhtml"))))
         (fm (xf:make-form-model form))
         (p (xf:make-scene-producer fm))
         (player (xsc1-player))
         (trace (xeval:evaluate-xpath
                 ;; the trace's URI as the engine writes it (internal record of 2026-12-16)
                 (format nil "json-to-xml(unparsed-text('~a'))"
                         (cl-xml-vocabularies/fn::path-to-file-uri
                          (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "data/address-trace.json")))))
         (n (xeval:evaluate-xpath "count(/*/*)" :environment (xeval:make-environment :context-item trace)))
         (frames (list (xf:scene-first-frame p)))
         (verdicts '()))
    (flet ((x (e) (xeval:evaluate-xpath e :environment (xeval:make-environment :context-item trace)))
           (holds (kind k v)
             (let ((svg (xsc1-parse (xsc1-svg player))))
               (if (string= kind "case")
                   (xsc1-true (format nil "let $cs := //*[@Q{~a}id = '~a']/* return count($cs) gt 1 and (every $c in $cs satisfies ($c/@visibility = 'visible') = ($c/@Q{~a}id = '~a'))" +xsc1-s+ k +xsc1-s+ v) svg)
                   (xsc1-true (format nil "string(//*[@Q{~a}id = '~a~~t']) = '~a'" +xsc1-s+ k v) svg)))))
      (xsc1-apply player (first frames))
      (loop for i from 1 to n
            for entry = (format nil "/*/*[~d]" i)
            do (if (eq :true (x (format nil "exists(~a/*[@key='expect'])" entry)))
                   (let ((kind (x (format nil "string(~a/*[@key='expect']/*/@key)" entry)))
                         (k (x (format nil "string(~a/*[@key='expect']/*/*/@key)" entry)))
                         (v (x (format nil "string(~a/*[@key='expect']/*/*)" entry))))
                     (push (list kind k v (holds kind k v)) verdicts))
                   (let ((key (x (format nil "string(~a/*[@key='control'])" entry)))
                         (value (let ((v (x (format nil "~a/*[@key='value']/string()" entry)))) (if (listp v) (first v) v))))
                     (if value (xf:form-controller-action fm :set-value key value) (xf:form-controller-action fm :activate key))
                     (let ((f (xf:scene-next-frame p))) (push f frames) (xsc1-apply player f)))))
      (list (reverse frames) (reverse verdicts) player fm
            (lambda (kind k v) (holds kind k v))))))

;;; ------------------------------------------------------------ the pins

(defun test-xquery-reader-xsc1-scene-frames ()
  "XSC1 (internal record of 2026-11-14): identity, minimal ops, the canonical text, the address
   trace on frames alone, fold = a fresh full frame."
  (format t "~%--- XSC1: the scene target's frames (internal record of 2026-11-14) ---~%")
  ;; H1/H2: identity and minimal ops on the node graph
  (destructuring-bind (first edit insert index delete reinsert)
      (xsc1-graph-run '((:set-value "px@2" "99") (:activate "add") (:set-index "nodes" 1) (:activate "del") (:activate "add")))
    (check "xsc1 H2: an edit inside repeat item 2 is one content op on that control's text"
           '(("content" "px~i2~t")) (xsc1-ops edit) :test #'equal)
    (check "xsc1 H1/H2: an insert inserts exactly the new item's subtree (id i3) and touches only the old current item's class"
           (xsc1-sorted '(("set" "nodes~i1") ("insert" "nodes~i3") ("insert" "nm~i3") ("insert" "nm~i3~t") ("insert" "px~i3") ("insert" "px~i3~t")))
           (xsc1-sorted (xsc1-ops insert))
           :test #'equal)
    (check "xsc1 H1: set-index 1 moves the current class only"
           '(("set" "nodes~i1") ("set" "nodes~i3")) (xsc1-ops index) :test #'equal)
    (let ((ops (xsc1-ops delete)))
      (check "xsc1 H1/H2: deleting item 1 removes exactly its subtree's root; the survivors keep ids i2, i3 (only s:key and class sets on them)"
             '(("remove" "nodes~i1"))
             (remove-if-not (lambda (o) (member (first o) '("remove" "insert") :test #'string=)) ops) :test #'equal)
      (check "xsc1 H1: every set after the delete names a survivor (i2 or i3) or the data-bound title"
             t (every (lambda (o) (or (string= (first o) "content")
                                      (search "~i2" (second o)) (search "~i3" (second o))))
                      (remove-if-not (lambda (o) (string= (first o) "set")) ops))))
    (check "xsc1 H1: an id is never reused — the next insert is i4"
           t (and (find '("insert" "nodes~i4") (xsc1-ops reinsert) :test #'equal) t))
    ;; H3: valid, canonical, deterministic
    (let ((frames (list first edit insert index delete reinsert)))
      (check "xsc1 H3: frame revisions are the producer's sequence 0, 1, 2 … (a set-index is a frame too)"
             '("0" "1" "2" "3" "4" "5")
             (mapcar (lambda (f) (xf::attr (first (xf::element-children (xsc1-parse f))) "revision")) frames)
             :test #'equal)
      (check "xsc1 H3: every node-graph frame is valid against scene-delta.rnc" t (every #'xsc1-valid-p frames))
      (check "xsc1 H3: every node-graph frame passes the independent canonical text check" t (every #'xsc1-canonical-p frames))
      (check "xsc1 H3: the same script on a fresh FormModel gives the same bytes"
             frames (xsc1-graph-run '((:set-value "px@2" "99") (:activate "add") (:set-index "nodes" 1) (:activate "del") (:activate "add")))
             :test #'equal)))
  (check "xsc1 H3 (planted): the canonical check refuses an unsorted start tag"
         nil (xsc1-canonical-p "<frame xmlns=\"u\" revision=\"1\"><set name=\"x\" id=\"a\"/></frame>"))
  (check "xsc1 H3 (planted): the canonical check refuses whitespace between elements"
         nil (xsc1-canonical-p "<frame xmlns=\"u\" revision=\"1\"> <remove id=\"a\"/></frame>"))
  (check "xsc1 H3 (planted): the grammar refuses an insert whose element has no s:id"
         nil (xsc1-valid-p "<frame xmlns=\"http://afluentlife.com/ns/ui-scene\" xmlns:svg=\"http://www.w3.org/2000/svg\" revision=\"1\"><insert><svg:g/></insert></frame>"))
  ;; H4: the address trace on frames alone; fold = fresh full frame
  (destructuring-bind (frames verdicts player fm holds) (xsc1-address-run)
    (dolist (v verdicts)
      (destructuring-bind (kind k value ok) v
        (check (format nil "xsc1 H4: the address trace's ~a ~a = ~s, read from the player's SVG alone" kind k value) t ok)))
    (check "xsc1 H4: the trace has its 8 expectations" 8 (length verdicts))
    (check "xsc1 H4: every address frame is valid and canonical"
           t (and (every #'xsc1-valid-p frames) (every #'xsc1-canonical-p frames)))
    (check "xsc1 H4 (planted): a wrong written address is refused" nil
           (funcall holds "value" "writtenAU" "not the address"))
    (check "xsc1 H4 (planted): a wrong case is refused" nil
           (funcall holds "case" "steps" "address-US"))
    (let ((fresh (xsc1-player)))
      (xsc1-apply fresh (xf:scene-first-frame (xf:make-scene-producer fm)))
      (check "xsc1 H4: fold(frames) = a fresh full frame, child order included"
             (xsc1-svg fresh) (xsc1-svg player) :test #'string=)))
  ;; internal record of 2026-11-15 S1: a move takes the item out of its old parent (the golden
  ;; frames hold no move; the Swift player's fold disagreed with this one's)
  (let* ((h "<frame xmlns=\"http://afluentlife.com/ns/ui-scene\" xmlns:s=\"http://afluentlife.com/ns/ui-scene\" xmlns:svg=\"http://www.w3.org/2000/svg\"")
         (player (xsc1-player)))
    (xsc1-apply player (format nil "~a full=\"true\" revision=\"0\"><insert><svg:svg s:id=\"scene\"/></insert><insert parent=\"scene\"><svg:g s:id=\"a\"/></insert><insert parent=\"scene\"><svg:g s:id=\"c\"/></insert></frame>" h))
    (xsc1-apply player (format nil "~a revision=\"1\"><move id=\"a\" parent=\"c\"/></frame>" h))
    (check "xsc1 internal record of 2026-11-15: a moved item leaves its old parent and appears once, under the new one"
           '(("c") ("a") "c")
           (destructuring-bind (nodes kids) player
             (list (gethash "scene" kids) (gethash "c" kids) (first (gethash "a" nodes))))
           :test #'equal))
  ;; decision of 2026-11-14 (David, 2026-11-14; §4.3): NEL and LINE SEPARATOR are
  ;; written as character references in attribute values and in text, as
  ;; Serialization 3.1 §5 does and the Swift port pins
  (let* ((nel (string (code-char #x85)))
         (ls (string (code-char #x2028)))
         (text (xf::scene-frame-text 1 (list (list :set "x" "class" (concatenate 'string "a" nel "b" ls "c"))
                                             (list :content "x" (concatenate 'string "d" ls "e" nel "f"))))))
    (check "xsc1 decision of 2026-11-14: a set value writes NEL and LS as &#133; and &#8232;"
           t (and (search "value=\"a&#133;b&#8232;c\"" text) t))
    (check "xsc1 decision of 2026-11-14: content writes LS and NEL as &#8232; and &#133;"
           t (and (search ">d&#8232;e&#133;f</content>" text) t))
    (check "xsc1 decision of 2026-11-14: neither character appears raw in the frame"
           nil (or (find (code-char #x85) text) (find (code-char #x2028) text)))
    (check "xsc1 decision of 2026-11-14: the frame is valid and parses back to both characters"
           (list t (concatenate 'string "a" nel "b" ls "c"))
           (list (xsc1-valid-p text)
                 (xf::attr (first (xf::element-children (first (xf::element-children (xsc1-parse text))))) "value"))
           :test #'equal)))
