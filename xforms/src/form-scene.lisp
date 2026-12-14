;;;; xforms/src/form-scene.lisp — the scene target's generic scene and its
;;;; canonical frames (internal record of 2026-11-14; docs/backlog/xforms-scene.xhtml §4).
;;;;
;;;; A running form's SCENE is a tree of SVG items, one per run-time UI object
;;;; (a switch, a case, a repeat, each repeat item, a control or group, and a
;;;; control's value as svg:text), each with a STABLE ID and, where it has
;;;; one, its feed key. A FRAME (xforms/data/scene-delta.rnc) is the
;;;; canonical difference of two scenes; the first frame is the difference
;;;; from the empty scene. Frames are the oracle Rust stage 1 compares BYTE
;;;; FOR BYTE (internal record of 2026-11-15), so every choice below is a rule of the form, not
;;;; a convenience: change one only with the note's §4 and the xsc1 pins.
;;;;
;;;; IDENTITY. A repeat item's id is minted once, in ui-objects document
;;;; order, from one counter per FormModel ("i1", "i2", …), and never reused
;;;; (FORM-MODEL-ITEM-IDS). A scene id is the object's IR key followed by
;;;; "~ID" for each repeat item around it, outermost first; a repeat item's
;;;; own group is its repeat's key followed by the same chain, ending with
;;;; its own id; a control's text is its id with "~t". The root is "scene".
;;;; Keys are NCNames, which never hold "~", so no two ids collide.
;;;; The feed key (KEY@1.2) is positional and goes in s:key; it may change,
;;;; the id never does.
;;;;
;;;; This module reads the model; it never writes it, and it changes nothing
;;;; the five widget targets read (the line protocol is untouched).

(in-package #:cl-xml-vocabularies-xforms)

(defparameter +scene-namespace-uri+ "http://afluentlife.com/ns/ui-scene"
  "The scene namespace (David, 2026-11-14: his own domain, /ns/ for room, no
   version in the URI), prefix s in the canonical form.")

(defparameter +svg-namespace-uri+ "http://www.w3.org/2000/svg")

(defun scene-delta-grammar-path ()
  "The frames' grammar, xforms/data/scene-delta.rnc."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "data/scene-delta.rnc"))

;;; ------------------------------------------------------------ identity

(defun item-id (fm node)
  "NODE's stable item id in FM, minted at first sight and never reused."
  (or (gethash node (form-model-item-ids fm))
      (setf (gethash node (form-model-item-ids fm))
            (format nil "i~d" (incf (form-model-next-item-id fm))))))

(defun mint-item-ids (fm)
  "Mint every repeat item's id not yet minted, in ui-objects document order
   (each repeat's items in collection order as the walk meets the repeat)."
  (loop for (e . rctx) in (ui-objects fm)
        when (string= (ir-name e) "repeat")
          do (dolist (item (repeat-items fm e rctx)) (item-id fm item))))

(defun scene-suffix (fm rctx)
  "The \"~ID\" chain of RCTX's items, outermost first (RCTX is innermost first)."
  (format nil "~{~~~a~}" (mapcar (lambda (p) (item-id fm (cdr p))) (reverse rctx))))

(defun rctx-of (element rctx)
  "The part of RCTX that binds the repeats around ELEMENT."
  (let ((keys (loop for a in (ir-ancestors element)
                    when (string= (ir-name a) "repeat") collect (attr a "key"))))
    (remove-if-not (lambda (p) (member (car p) keys :test #'equal)) rctx)))

(defun scene-object-id (fm e rctx)
  (concatenate 'string (attr e "key") (scene-suffix fm (rctx-of e rctx))))

(defun scene-item-group-id (fm repeat rctx item)
  (concatenate 'string (attr repeat "key")
               (scene-suffix fm (acons (attr repeat "key") item (rctx-of repeat rctx)))))

(defun scene-parent-id (fm e rctx)
  "The scene id of E's nearest scene-bearing ancestor: a repeat item's group
   (through its template), a switch, case, repeat, control or group, or the
   root."
  (loop for a in (ir-ancestors e)
        for name = (ir-name a)
        do (cond ((string= name "template")
                  (let ((repeat (ir-parent a)))
                    (return (scene-item-group-id fm repeat rctx
                                                 (cdr (assoc (attr repeat "key") rctx :test #'equal))))))
                 ((member name '("switch" "case" "repeat" "control" "group") :test #'string=)
                  (return (scene-object-id fm a rctx))))
        finally (return "scene")))

;;; ------------------------------------------------------------ the scene
;;; An item: (ID PARENT TAG ATTRS TEXT), ATTRS an alist of (QNAME . VALUE)
;;; sorted by QNAME, s:key among them; TEXT a string or NIL. A scene is its
;;; items in document order, every parent before its children.

(defun scene-attrs (&rest pairs)
  (sort (loop for (k v) on pairs by #'cddr when v collect (cons k v)) #'string< :key #'car))

(defun control-scene-value (fm e rctx s)
  "The text a control shows: its bound node's value, or an unbound output's
   value expression (XForms 1.1 §8.1.5); NIL for a trigger, a submit, or a
   control with neither."
  (cond ((member (attr e "kind") '("trigger" "submit") :test #'equal) nil)
        (s (getf s :value))
        (t (let ((x (and (equal (attr e "kind") "output")
                         (find "value" (named-children e "expression")
                               :key (lambda (x) (attr x "attribute")) :test #'equal))))
             (and x (fm-string fm (attr x "expr") (in-scope-context fm e rctx) :on-error :value))))))

(defun object-label (fm e rctx)
  "E's label, as its generic scene item carries it in s:label (internal record of 2026-11-15 H8;
   XForms 1.1 §8.2.1): with a binding (ref or bind), the string value of the
   first node it selects, \"\" for none, as LABEL-LINES reads it; with a value
   expression, that evaluated in E's in-scope context; else its inline text.
   NIL when E has no label."
  (let ((label (first (named-children e "label"))))
    (when label
      (cond ((or (attr label "ref") (attr label "bind"))
             (let ((n (first (ui-binding-nodes fm label rctx))))
               (if n (nav:string-value n) "")))
            ((named-children label "expression")
             (fm-string fm (attr (first (named-children label "expression")) "expr")
                        (in-scope-context fm e rctx) :on-error :value))
            (t (or (attr label "text") ""))))))

(defun object-items (fm e rctx parent &key (id (scene-object-id fm e rctx)) (text-child t))
  "The items of the run-time UI object E in RCTX under PARENT, as the generic
   scene renders it (the note's §4.1), in document order: a repeat's group and
   one group per item; a switch's, case's, control's or group's group, a
   control's or group's carrying its label as s:label (internal record of 2026-11-15 H8); a
   control's value as svg:text when TEXT-CHILD. One owner for both scenes,
   the generic and the authored (internal record of 2026-11-14), so they cannot drift."
  (let ((name (ir-name e)) (key (object-feed-key fm e rctx)) (items '()))
    (flet ((add (id parent tag attrs &optional text)
             (push (list id parent tag attrs text) items)))
      (cond
        ((string= name "repeat")
         (add id parent "g" (scene-attrs "s:key" key))
         (let ((index (repeat-index fm e rctx))
               (positions (item-positions fm e rctx)))
           (loop for item in (repeat-items fm e rctx)
                 for pos from 1
                 do (add (scene-item-group-id fm e rctx item) id "g"
                         (scene-attrs "class" (and (= pos index) "current")
                                      "s:key" (item-key (attr e "key") (append positions (list pos))))))))
        ((string= name "switch")
         (add id parent "g" (scene-attrs "s:key" key)))
        ((string= name "case")
         (add id parent "g"
              (scene-attrs "s:key" key
                           "visibility" (if (eq (selected-case fm (ir-parent e) rctx) e) "visible" "hidden"))))
        ((member name '("control" "group") :test #'string=)
         (let* ((s (object-state fm e rctx))
                (attrs (scene-attrs
                        "class" (and s (format nil "~(~a~)~:[~; readonly~]~:[~; required~]"
                                               (validity-name (getf s :validity))
                                               (getf s :readonly) (getf s :required)))
                        "s:key" key
                        ;; internal record of 2026-11-15 H8: what a player names the control by
                        "s:label" (object-label fm e rctx)
                        ;; internal record of 2026-11-16 H2: a range's bounds and step, what a
                        ;; player adjusts it by (XForms 1.1 §8.1.7); only
                        ;; when it is bounded both ways
                        "s:range" (and (equal (attr e "kind") "range") (attr e "start") (attr e "end")
                                       (format nil "~a ~a~@[ ~a~]" (attr e "start") (attr e "end") (attr e "step")))
                        "visibility" (and s (if (getf s :relevant) "visible" "hidden")))))
           (add id parent "g" attrs)
           (when (and text-child (string= name "control"))
             (let ((v (control-scene-value fm e rctx s)))
               ;; TEXT-CHILD :HIDDEN: the control has an authored face that
               ;; shows its value; the text stays, hidden, for a player's
               ;; screen reader (internal record of 2026-11-16)
               (when v (add (concatenate 'string id "~t") id "text"
                            (if (eq text-child :hidden) (scene-attrs "visibility" "hidden") '())
                            v))))))))
    (nreverse items)))

(defun form-scene (fm &optional substrate)
  "FM's scene: a list of items in document order. With SUBSTRATE — a scene
   substrate document (internal record of 2026-11-14) — the AUTHORED scene its fragments and the
   IR's host bindings render (AUTHORED-SCENE); without, the GENERIC scene
   (this file's header; internal record of 2026-11-14)."
  (if substrate
      (authored-scene fm substrate)
      (progn
        (mint-item-ids fm)
        (cons (list "scene" nil "svg" '() nil)
              (loop for (e . rctx) in (ui-objects fm)
                    append (object-items fm e rctx (scene-parent-id fm e rctx)))))))

(defparameter +scene-gesture-attributes+ '("tap" "drag" "track" "connect" "accept" "viewport" "shortcut" "live")
  "The scene namespace's gesture and key bindings a substrate element may
   carry into a frame (scene-delta.rnc). s:live names the gestures on the
   item whose position the player sends while they last (internal record of 2026-11-15).
   s:track (internal record of 2026-11-16 H1) is DEPRECATED (decision of 2026-11-26): kept one release as
   an alias of the PlaneSensor (+SCENE-SENSOR-NODES+, internal record of 2026-11-26), read as
   one by the s:track alias below, and going in the next main integration
   after the one that lands internal record of 2026-11-26 and internal record of 2026-11-26.")

(defparameter +scene-sensor-nodes+ '("TouchSensor" "PlaneSensor" "CylinderSensor")
  "X3D's pointing-device sensors the scene mirrors (ISO/IEC 19775-1:2023
   clause 20; internal record of 2026-11-26, decision of 2026-11-26): s: elements under their X3D names, a
   child of the item whose geometry they sense, their fields s: attributes
   (scene-delta.rnc). AUTHORED-SCENE renders each as an item named
   \"s:NODE\"; SphereSensor is named by the clause and not built.")

;;; THE s:track ALIAS (decision of 2026-11-26; internal record of 2026-11-26), DEPRECATED: it goes in the
;;; next main integration after the one that lands internal record of 2026-11-26 and internal record of 2026-11-26.
;;; One owner for one equivalence: s:track="E" on an item IS a PlaneSensor
;;; child with s:ending E (s:live "true" when the item's s:live names
;;; "track"), unclamped, and the s:x and s:y the track reported ARE its
;;; trackPoint_changed's first two numbers. Read both ways, so a scene written
;;; with s:track gestures through the PlaneSensor, and a player that reads
;;; s:track (selvedge's ScenePlayer) still drives a PlaneSensor's scene:
;;; AUTHORED-SCENE (SCENE-TRACK-ALIAS-SENSOR, SCENE-TRACK-ALIAS-PARENTS), the
;;; event context (SCENE-TRACK-ALIAS-CONTEXT) and the slice
;;; (SCENE-TRACK-ALIAS-EXPRESSION). The headless player has no s:track code.
(defun scene-track-alias-sensor (id parent attrs)
  "The PlaneSensor item, ID under PARENT, that an item whose attributes are
   ATTRS is read as when it carries s:track (the s:track alias, decision
   973): s:ending the track's ending, s:live \"true\" when the item's s:live
   names \"track\", no clamp. NIL when ATTRS carry no s:track."
  (let ((ending (cdr (assoc "s:track" attrs :test #'string=))))
    (when ending
      (list id parent "s:PlaneSensor"
            (cons (cons "s:ending" ending)
                  (and (member "track" (uiop:split-string (or (cdr (assoc "s:live" attrs :test #'string=)) ""))
                               :test #'string=)
                       (list (cons "s:live" "true"))))
            nil))))

(defun scene-track-alias-parents (items)
  "ITEMS (a scene, in document order) with the parent of every PlaneSensor
   carrying the s:track the sensor is read as (the s:track alias, decision
   973): s:track its s:ending, and \"track\" in its s:live when the sensor's
   s:live is \"true\" — what a player that reads s:track drives. A parent
   that already carries s:track keeps it; of two PlaneSensors under one
   parent, the first gives it."
  (let ((index (make-hash-table :test #'equal)))
    (dolist (i items) (setf (gethash (first i) index) i))
    (dolist (i items items)
      (destructuring-bind (id parent local attrs text) i
        (declare (ignore id text))
        (let ((p (and parent (gethash parent index))))
          (when (and p (string= local "s:PlaneSensor") (cdr (assoc "s:ending" attrs :test #'string=))
                     (not (assoc "s:track" (fourth p) :test #'string=)))
            (let* ((pattrs (fourth p))
                   (live (uiop:split-string (or (cdr (assoc "s:live" pattrs :test #'string=)) "")))
                   (live (if (and (equal (cdr (assoc "s:live" attrs :test #'string=)) "true")
                                  (not (member "track" live :test #'string=)))
                             (append (remove "" live :test #'string=) (list "track"))
                             (remove "" live :test #'string=))))
              (setf (fourth p)
                    (sort (append (list (cons "s:track" (cdr (assoc "s:ending" attrs :test #'string=))))
                                  (and live (list (cons "s:live" (format nil "~{~a~^ ~}" live))))
                                  (remove "s:live" pattrs :key #'car :test #'string=))
                          #'string< :key #'car)))))))))

(defun scene-track-alias-context (context)
  "CONTEXT (a gesture's event context, an alist) with the s:track alias's
   names filled in where it lacks them (decision of 2026-11-26): s:x and s:y from
   s:trackPoint_changed's first two numbers, so an action written for
   s:track reads a PlaneSensor's record; s:trackPoint_changed as \"X Y 0\"
   from s:x and s:y, so a PlaneSensor's action reads a track's gesture."
  (flet ((v (name) (let ((c (assoc name context :test #'string=))) (and (stringp (cdr c)) (cdr c)))))
    (let ((tp (v "s:trackPoint_changed")) (x (v "s:x")) (y (v "s:y")))
      (cond ((and tp (not (or x y)))
             (let ((n (cl-ppcre:split "[\\s,]+" (string-trim " " tp))))
               (if (>= (length n) 2)
                   (append context (list (cons "s:x" (first n)) (cons "s:y" (second n))))
                   context)))
            ((and x y (not tp) (not (assoc "s:trackPoint_changed" context :test #'string=)))
             (append context (list (cons "s:trackPoint_changed" (format nil "~a ~a 0" x y)))))
            (t context)))))

(defun scene-track-alias-expression (text direction)
  "TEXT, a slice expression (SLICE-REWRITE's: event('s:N') as $event-N),
   read through the s:track alias (decision of 2026-11-26). DIRECTION :SENSOR, for a
   PlaneSensor's own write: $event-x and $event-y as trackPoint_changed's
   first and second numbers. :TRACK, for the write a player that reads
   s:track evaluates on the sensor's parent: $event-trackPoint_changed as
   \"X Y 0\" from $event-x and $event-y."
  (ecase direction
    (:sensor
     (cl-ppcre:regex-replace-all
      "\\$event-([xy])(?![-\\w.])" text
      (lambda (match axis) (declare (ignore match))
        (format nil "tokenize($event-trackPoint_changed)[~d]" (if (string= axis "x") 1 2)))
      :simple-calls t))
    (:track
     (cl-ppcre:regex-replace-all
      "\\$event-trackPoint_changed(?![-\\w.])" text
      "concat($event-x, ' ', $event-y, ' 0')"))))

(defun host-binding-attributes (fm host rctx)
  "The IR host binding HOST's attributes in RCTX: each AVT's parts joined, an
   expression evaluated by the model in the binding's in-scope context (a
   repeat template's item), as an output's value expression is."
  (let ((context (in-scope-context fm host rctx)))
    (loop for avt in (named-children host "avt")
          collect (cons (attr avt "name")
                        (format nil "~{~a~}"
                                (loop for part in (element-children avt)
                                      collect (if (string= (ir-name part) "literal")
                                                  (attr part "text")
                                                  (fm-string fm (attr part "expr") context :on-error :value))))))))

(defun substrate-static-attributes (element)
  "A substrate ELEMENT's attributes as scene item attributes: its plain ones,
   and its gesture bindings as s:NAME; s:host is the IR's, not a frame's."
  (loop for a in (nav:attributes element)
        for uri = (nav:namespace-uri a) for local = (nav:local-name a)
        when (or (null uri) (equal uri ""))
          collect (cons local (nav:string-value a))
        when (and (equal uri +scene-namespace-uri+) (member local +scene-gesture-attributes+ :test #'string=))
          collect (cons (format nil "s:~a" local) (nav:string-value a))))

(define-condition scene-substrate-cycle (error)
  ((chain :initarg :chain :reader scene-substrate-cycle-chain
          :documentation "The files of the chain, nearest first, ending with the one met again."))
  (:report (lambda (c s)
             (format s "scene substrate extends chain cycles: ~{~a~^ → ~}" (scene-substrate-cycle-chain c))))
  (:documentation "A scene substrate's `extends' chain met a document twice (internal record of 2026-11-14)."))

(defun load-scene-substrate (path)
  "The scene substrate at PATH and the documents its `extends' chain names,
   parsed, NEAREST FIRST (internal record of 2026-11-14): each extends resolved against its own
   document's directory (a relative reference, or a file: URI). A document
   met twice signals SCENE-SUBSTRATE-CYCLE. The compiler's default is a
   document like any other: written to a file (SCENE-SUBSTRATE-TO-STRING),
   an integrator's substrate names it."
  (loop with chain = '() and seen = '()
        for file = (uiop:truename* (pathname path))
          then (let ((ref (attr (first (element-children (first chain))) "extends")))
                 (and ref
                      (let ((rel (if (and (> (length ref) 5) (string= "file:" ref :end2 5)) (subseq ref 5) ref)))
                        (or (uiop:truename* (merge-pathnames rel (uiop:pathname-directory-pathname (first seen))))
                            (error "scene substrate ~a extends ~a, which does not exist" (first seen) ref)))))
        while file
        do (when (member file seen :test #'equal)
             (error 'scene-substrate-cycle
                    :chain (mapcar #'namestring (reverse (cons file seen)))))
           (push file seen)
           (push (nav:parse-xml (coerce (uiop:read-file-string file) '(simple-array character (*)))) chain)
        finally (return (nreverse chain))))

(defvar *scene-host-sink* nil
  "When a cons cell, AUTHORED-SCENE pushes onto its car, for each scene item
   that names an IR host binding, (ID HOST RCTX): what a drag's dependency
   slice (internal record of 2026-11-15, scene-slice.lisp) needs to re-evaluate the item's
   attributes off the image. NIL, the default: nothing is recorded.")

(defun authored-scene (fm substrate)
  "FM's AUTHORED scene (internal record of 2026-11-14; the note's §5): SUBSTRATE's root fragment
   rendered from the top, each SVG element an item with its static attributes
   and, where it names an IR host binding (s:host), the binding's attributes
   evaluated in context; each s:slot the keyed run-time UI object it names, as
   the generic scene renders it (OBJECT-ITEMS), followed by its own fragment
   rendered inside it — a repeat's once per item, in that item's context; an
   svg:text's content its text and the values of the controls slotted in it;
   an svg:style's content its sheet, in the scene's CSS subset (internal record of 2026-11-15,
   SCENE-STYLE-REFUSED otherwise), its white space collapsed.
   Ids: the root's svg is \"scene\"; an SVG element is its scope's id (the
   root, or the object or repeat item whose fragment it is in) then \"~eN\",
   N its place among the fragment's SVG elements and sensors. A sensor
   (+SCENE-SENSOR-NODES+; internal record of 2026-11-26) is an item named \"s:NODE\" with its s:
   fields, under the item it is a child of. Through the s:track alias
   (decision of 2026-11-26, DEPRECATED), an item's s:track is read as a PlaneSensor,
   its last child (SCENE-TRACK-ALIAS-SENSOR), and every PlaneSensor's parent
   carries the s:track it is read as (SCENE-TRACK-ALIAS-PARENTS)."
  (mint-item-ids fm)
  (let ((fragments (make-hash-table :test #'equal))
        (hosts (make-hash-table :test #'equal))
        (objects (make-hash-table :test #'equal))
        (items '()))
    ;; SUBSTRATE is one document or an extends chain, nearest first
    ;; (LOAD-SCENE-SUBSTRATE): the base's fragments, then each nearer
    ;; document's over them by `for' — the nearest wins (internal record of 2026-11-14)
    (dolist (doc (reverse (if (listp substrate) substrate (list substrate))))
      (dolist (f (element-children (first (element-children doc))))
        (when (string= (nav:local-name f) "fragment")
          (setf (gethash (or (attr f "for") :root) fragments) f))))
    (dolist (h (ir-descendants (ir-root fm)))
      (when (string= (ir-name h) "host") (setf (gethash (attr h "key") hosts) h)))
    (loop for o in (ui-objects fm) do (push o (gethash (attr (car o) "key") objects)))
    (labels ((svg-p (n) (and (eq (nav:node-type n) :element) (equal (nav:namespace-uri n) +svg-namespace-uri+)))
             (slot-p (n) (and (eq (nav:node-type n) :element) (equal (nav:namespace-uri n) +scene-namespace-uri+)
                              (string= (nav:local-name n) "slot")))
             (sensor-p (n) (and (eq (nav:node-type n) :element) (equal (nav:namespace-uri n) +scene-namespace-uri+)
                                (member (nav:local-name n) +scene-sensor-nodes+ :test #'string=)))
             (object (key rctx)
               ;; the run-time object KEY names in RCTX: its own repeats' items
               (find-if (lambda (o) (equal (rctx-of (car o) (cdr o)) (rctx-of (car o) rctx)))
                        (gethash key objects)))
             (attrs-of (el rctx)
               (let ((host (attr el "host" +scene-namespace-uri+)))
                 (sort (append (substrate-static-attributes el)
                               (and host (gethash host hosts) (host-binding-attributes fm (gethash host hosts) rctx)))
                       #'string< :key #'car)))
             (text-of (el rctx)
               (format nil "~{~a~}"
                       (loop for n in (nav:child-nodes el)
                             collect (cond ((eq (nav:node-type n) :text) (nav:string-value n))
                                           ((slot-p n)
                                            (let ((o (object (attr n "key") rctx)))
                                              (or (and o (string= (ir-name (car o)) "control")
                                                       (control-scene-value fm (car o) (cdr o) (object-state fm (car o) (cdr o))))
                                                  "")))
                                           (t "")))))
             (fragment (key rctx parent scope)
               (let ((f (gethash key fragments)) (counter (list 0)))
                 (when f
                   (dolist (n (nav:child-nodes f)) (node n rctx parent scope counter)))))
             (node (n rctx parent scope counter)
               (cond ((svg-p n)
                      (let ((id (if (and (null parent) (eq scope :root)) "scene"
                                    (format nil "~a~~e~d" (if (eq scope :root) "scene" scope) (incf (car counter))))))
                        (let ((host (attr n "host" +scene-namespace-uri+)))
                          (when (and *scene-host-sink* host (gethash host hosts))
                            (push (list id (gethash host hosts) rctx) (car *scene-host-sink*))))
                        (if (member (nav:local-name n) '("text" "style") :test #'string=)
                            ;; content, not children: an svg:text's text, a
                            ;; style element's sheet, refused here when outside
                            ;; the subset (internal record of 2026-11-15) so no frame carries it
                            (let ((text (text-of n rctx)))
                              ;; a sheet's white space is collapsed, the
                              ;; canonical form: the subset holds no quoted
                              ;; string, so this changes no meaning
                              (when (string= (nav:local-name n) "style")
                                (parse-scene-style text)
                                (setf text (scene-style-collapse text)))
                              (push (list id parent (nav:local-name n) (attrs-of n rctx) text) items))
                            (let ((attrs (attrs-of n rctx)))
                              (push (list id parent (nav:local-name n) attrs nil) items)
                              (dolist (c (nav:child-nodes n)) (node c rctx id scope counter))
                              ;; the s:track alias (decision of 2026-11-26): s:track is
                              ;; read as a PlaneSensor, its last child, unless
                              ;; one with its ending is written there
                              (unless (some (lambda (c) (and (sensor-p c) (string= (nav:local-name c) "PlaneSensor")
                                                             (equal (attr c "ending" +scene-namespace-uri+)
                                                                    (cdr (assoc "s:track" attrs :test #'string=)))))
                                            (nav:child-nodes n))
                                (let ((sensor (scene-track-alias-sensor
                                               (format nil "~a~~e~d" (if (eq scope :root) "scene" scope) (1+ (car counter)))
                                               id attrs)))
                                  (when sensor (incf (car counter)) (push sensor items))))))))
                     ;; a pointing-device sensor (internal record of 2026-11-26): an item named
                     ;; s:NODE, its s: fields as written, counted among the
                     ;; fragment's elements
                     ((sensor-p n)
                      (push (list (format nil "~a~~e~d" (if (eq scope :root) "scene" scope) (incf (car counter)))
                                  parent (format nil "s:~a" (nav:local-name n))
                                  (sort (loop for a in (nav:attributes n)
                                              when (equal (nav:namespace-uri a) +scene-namespace-uri+)
                                                collect (cons (format nil "s:~a" (nav:local-name a)) (nav:string-value a)))
                                        #'string< :key #'car)
                                  nil)
                            items))
                     ((slot-p n) (slot (attr n "key") rctx parent))))
             (slot (key rctx parent)
               (let ((o (object key rctx)))
                 (when o
                   (destructuring-bind (e . orctx) o
                     ;; a control with its own fragment (a face) shows its
                     ;; value there: its generic value text is hidden
                     (setf items (revappend (object-items fm e orctx parent
                                                          :text-child (if (and (string= (ir-name e) "control")
                                                                               (gethash key fragments))
                                                                          :hidden t))
                                            items))
                     (if (string= (ir-name e) "repeat")
                         (loop for item in (repeat-items fm e orctx)
                               for group = (scene-item-group-id fm e orctx item)
                               do (fragment key (acons (attr e "key") item orctx) group group))
                         (fragment key orctx (scene-object-id fm e orctx) (scene-object-id fm e orctx))))))))
      (fragment :root '() nil :root))
    (scene-track-alias-parents (nreverse items))))

;;; ------------------------------------------------------------ the diff
;;; Canonical op order (the note's §4.2): removes (old document order, only
;;; the roots of removed subtrees: a remove takes the subtree), moves
;;; (retained siblings whose order changed, per parent in new document
;;; order), inserts (new document order, one element each, with parent and,
;;; when a retained sibling follows, before), sets (retained items in new
;;; document order, attribute names in codepoint order), contents (retained
;;; items in new document order).

(defun scene-index (scene)
  (let ((h (make-hash-table :test #'equal)))
    (dolist (i scene h) (setf (gethash (first i) h) i))))

(defun scene-children (scene)
  (let ((h (make-hash-table :test #'equal)))
    (dolist (i scene) (when (second i) (push (first i) (gethash (second i) h))))
    (maphash (lambda (k v) (setf (gethash k h) (nreverse v))) h)
    h))

(defun scene-diff (old new)
  "The ops (as lists: (:remove id) (:move id parent before) (:insert item
   before) (:set id name value) (:content id text)) taking scene OLD to NEW."
  (let* ((oi (scene-index old)) (ni (scene-index new))
         (ok (scene-children old)) (nk (scene-children new))
         (retained (lambda (id) (and (gethash id oi) (gethash id ni))))
         (ops '()))
    ;; removes: subtree roots only
    (dolist (o old)
      (unless (gethash (first o) ni)
        (when (or (null (second o)) (gethash (second o) ni))
          (push (list :remove (first o)) ops))))
    ;; moves: per parent, retained children whose relative order changed
    (dolist (n new)
      (when (funcall retained (first n))
        (let ((was (remove-if-not retained (gethash (first n) ok)))
              (now (remove-if-not retained (gethash (first n) nk))))
          (unless (equal was now)
            (loop for (c . rest) on now
                  do (push (list :move c (first n) (first rest)) ops))))))
    ;; inserts: before the next retained sibling, if any
    (dolist (n new)
      (unless (gethash (first n) oi)
        (let* ((siblings (and (second n) (gethash (second n) nk)))
               (after (rest (member (first n) siblings :test #'string=))))
          (push (list :insert n (find-if retained after)) ops))))
    ;; sets and contents on retained items
    (let ((sets '()) (contents '()))
      (dolist (n new)
        (let ((o (gethash (first n) oi)))
          (when o
            (dolist (name (sort (remove-duplicates (mapcar #'car (append (fourth o) (fourth n))) :test #'string=)
                                #'string<))
              (let ((was (cdr (assoc name (fourth o) :test #'string=)))
                    (now (cdr (assoc name (fourth n) :test #'string=))))
                (unless (equal was now) (push (list :set (first n) name now) sets))))
            (unless (equal (fifth o) (fifth n))
              (push (list :content (first n) (or (fifth n) "")) contents)))))
      (append (nreverse ops) (nreverse sets) (nreverse contents)))))

;;; ------------------------------------------------------------ the bytes
;;; The canonical form (the note's §4.3): no XML declaration; double quotes;
;;; attributes in codepoint order of their qualified names; the frame's three
;;; namespace declarations first, in the order xmlns, xmlns:s, xmlns:svg;
;;; scene elements prefixed svg: (a sensor s:, internal record of 2026-11-26), scene attributes s:; no whitespace between
;;; elements; an element with no content self-closed; in attribute values &
;;; < > " and tab, newline, carriage return escaped (&#9; &#10; &#13;), in
;;; text & < > and carriage return.

(defun scene-escape (string attribute-p)
  (with-output-to-string (o)
    (loop for c across string
          do (case c
               (#\& (write-string "&amp;" o))
               (#\< (write-string "&lt;" o))
               (#\> (write-string "&gt;" o))
               (#\Return (write-string "&#13;" o))
               ;; decision of 2026-11-14: Serialization 3.1 §5; an XML 1.1 parser
               ;; would normalize them to a newline (§4.3)
               (#.(code-char #x85) (write-string "&#133;" o))
               (#.(code-char #x2028) (write-string "&#8232;" o))
               (t (cond ((and attribute-p (char= c #\")) (write-string "&quot;" o))
                        ((and attribute-p (char= c #\Tab)) (write-string "&#9;" o))
                        ((and attribute-p (char= c #\Newline)) (write-string "&#10;" o))
                        (t (write-char c o))))))))

(defun write-scene-element (out qname attrs &optional text)
  "QNAME with ATTRS (an alist, written in codepoint order) and TEXT."
  (format out "<~a" qname)
  (dolist (a (sort (copy-list attrs) #'string< :key #'car))
    (format out " ~a=\"~a\"" (car a) (scene-escape (cdr a) t)))
  (if (and text (plusp (length text)))
      (format out ">~a</~a>" (scene-escape text nil) qname)
      (write-string "/>" out)))

(defun scene-frame-text (revision ops &key full)
  "The canonical text of a frame of REVISION holding OPS (SCENE-DIFF's)."
  (with-output-to-string (out)
    (format out "<frame xmlns=\"~a\" xmlns:s=\"~a\" xmlns:svg=\"~a\"~:[~; full=\"true\"~] revision=\"~d\""
            +scene-namespace-uri+ +scene-namespace-uri+ +svg-namespace-uri+ full revision)
    (if (null ops)
        (write-string "/>" out)
        (progn
          (write-string ">" out)
          (dolist (op ops)
            (ecase (first op)
              (:remove (write-scene-element out "remove" (list (cons "id" (second op)))))
              (:move (write-scene-element out "move" (remove nil (list (cons "id" (second op)) (cons "parent" (third op))
                                                                      (and (fourth op) (cons "before" (fourth op)))))))
              (:set (write-scene-element out "set" (remove nil (list (cons "id" (second op)) (cons "name" (third op))
                                                                     (and (fourth op) (cons "value" (fourth op)))))))
              (:content (write-scene-element out "content" (list (cons "id" (second op))) (third op)))
              (:insert
               (destructuring-bind (id parent tag attrs text) (second op)
                 (format out "<insert")
                 (dolist (a (sort (remove nil (list (and (third op) (cons "before" (third op)))
                                                    (and parent (cons "parent" parent))))
                                  #'string< :key #'car))
                   (format out " ~a=\"~a\"" (car a) (scene-escape (cdr a) t)))
                 (write-string ">" out)
                 ;; a sensor's tag is already qualified, s:NODE (internal record of 2026-11-26)
                 (write-scene-element out (if (find #\: tag) tag (format nil "svg:~a" tag)) (acons "s:id" id attrs) text)
                 (write-string "</insert>" out)))))
          (write-string "</frame>" out)))))

;;; ------------------------------------------------------------ the producer

(defstruct (scene-producer (:constructor %make-scene-producer))
  "A running form's frame source: the last scene sent, and the revision;
   SUBSTRATE, a scene substrate document, makes the scene the authored one
   (internal record of 2026-11-14), else the generic one (internal record of 2026-11-14)."
  fm (scene '()) (revision 0) (substrate nil))

(defun make-scene-producer (fm &key substrate)
  "A producer of FM's frames; SUBSTRATE, a parsed scene substrate document
   (the compiler's default, SCENE-SUBSTRATE-TO-STRING's, or an integrator's),
   for an SVG-hosted form's authored scene."
  (%make-scene-producer :fm fm :substrate substrate))

(defun scene-first-frame (producer)
  "The full frame: the whole current scene, from the empty one."
  (let ((scene (form-scene (scene-producer-fm producer) (scene-producer-substrate producer))))
    (setf (scene-producer-scene producer) scene
          (scene-producer-revision producer) 0)
    (scene-frame-text 0 (scene-diff '() scene) :full t)))

(defun scene-next-frame (producer)
  "The frame from the last scene sent to the current one, numbered one more
   than the last frame (the producer's sequence, scene-delta.rnc)."
  (let* ((fm (scene-producer-fm producer))
         (scene (form-scene fm (scene-producer-substrate producer)))
         (ops (scene-diff (scene-producer-scene producer) scene)))
    (setf (scene-producer-scene producer) scene)
    (scene-frame-text (incf (scene-producer-revision producer)) ops)))

(defun scene-full-frame (producer)
  "A FULL frame of the scene last sent, numbered with the last frame's
   revision: what a player that missed a frame, or joined late, asks for
   (internal record of 2026-11-15 H3). Unlike SCENE-FIRST-FRAME it changes nothing: the
   producer's numbering goes on, so the players that missed nothing see no
   gap. Before any frame, the first frame."
  (if (scene-producer-scene producer)
      (scene-frame-text (scene-producer-revision producer)
                        (scene-diff '() (scene-producer-scene producer)) :full t)
      (scene-first-frame producer)))

(define-condition scene-event-refused (error)
  ((reason :initarg :reason :reader scene-event-refused-reason))
  (:report (lambda (c s) (format s "scene event refused: ~a" (scene-event-refused-reason c))))
  (:documentation "An events document a producer will not apply (internal record of 2026-11-14):
   nothing of it has been applied when this is signalled."))

(defun scene-id-item-node (fm id)
  "The instance node of the repeat item the scene id ID lies in: its last
   ~iN segment, through FM's stable item ids; refused when ID names none."
  (let* ((parts (uiop:split-string id :separator '(#\~)))
         (item (find-if (lambda (p) (and (> (length p) 1) (char= (char p 0) #\i)
                                         (every #'digit-char-p (subseq p 1))))
                        (reverse parts))))
    (or (and item
             (loop for node being the hash-keys of (form-model-item-ids fm)
                     using (hash-value v)
                   when (string= v item) return node))
        (error 'scene-event-refused :reason (format nil "~a lies in no live repeat item" id)))))

(defun scene-ending-action (fm ending)
  "The IR action whose `ending' is ENDING (the form's s:ending); refused when
   none is, or more than one."
  (let ((hits (remove-if-not (lambda (e) (and (string= (ir-name e) "action") (equal (attr e "ending") ending)))
                             (ir-descendants (ir-root fm)))))
    (if (= (length hits) 1)
        (first hits)
        (error 'scene-event-refused
               :reason (format nil "~:[no~;more than one~] action ends the gesture ~a" hits ending)))))

(defun action-event-names (action)
  "The event() property names ACTION's expressions read, its nested actions'
   included: every literal argument of event(...) in an expression's text or
   a binding's ref. A gesture must supply each (SCENE-HANDLE-EVENTS refuses
   it otherwise): an absent property makes a binding fail, and XForms 1.1
   makes a binding exception fatal to the whole form (internal record of 2026-11-14, found by
   its context sabotage)."
  (let ((names '()))
    (labels ((scan (text)
               (when text
                 (cl-ppcre:do-register-groups (a b) ("event\\(\\s*(?:'([^']*)'|\"([^\"]*)\")\\s*\\)" text)
                   (pushnew (or a b) names :test #'string=))))
             (walk (e)
               (scan (attr e "ref"))
               (dolist (c (element-children e))
                 (if (string= (ir-name c) "expression") (scan (attr c "expr")) (walk c)))))
      (walk action))
    (sort names #'string<)))

(defun gesture-context (fm gesture)
  "GESTURE's `with's as the event context event() reads (internal record of 2026-11-14): a value
   as a string, a ref (a scene id) as a one-node node-set holding its repeat
   item's instance node (SCENE-ID-ITEM-NODE, which refuses a dead one); the
   s:track alias's names filled in (SCENE-TRACK-ALIAS-CONTEXT, decision
   973)."
  (scene-track-alias-context
   (loop for w in (named-children gesture "with")
         collect (cons (attr w "name")
                       (if (attr w "ref")
                           (list (scene-id-item-node fm (attr w "ref")))
                           (attr w "value"))))))

(defun scene-handle-events (producer text)
  "Apply the events document TEXT (scene-delta.rnc's events) from a player
   to PRODUCER's form, in order, and answer with the next frame (internal record of 2026-11-14).
   set-value, activate and set-index are FORM-CONTROLLER-ACTION's verbs on
   feed keys. A gesture runs the IR action its ending names as an outermost
   handler, its `with's the event context event() reads: a value as a
   string, a ref as its repeat item's instance node (one-node node-set).
   Everything is resolved FIRST: an unknown ending or a ref to no live item
   signals SCENE-EVENT-REFUSED before any event is applied. Ink is the
   host's (the sketch loop), not the form's, and is left alone here."
  (let* ((fm (scene-producer-fm producer))
         (events (element-children (first (element-children (nav:parse-xml (coerce text '(simple-array character (*))))))))
         (plan (loop for e in events
                     for name = (nav:local-name e)
                     collect (cond
                               ((string= name "gesture")
                                (let* ((action (scene-ending-action fm (attr e "ending")))
                                       (context (gesture-context fm e))
                                       (missing (set-difference (action-event-names action) (mapcar #'car context)
                                                                :test #'string=)))
                                  (when missing
                                    (error 'scene-event-refused
                                           :reason (format nil "the gesture ~a lacks ~{~a~^, ~}, which its action reads"
                                                           (attr e "ending") (sort missing #'string<))))
                                  (list :gesture action context)))
                               ((string= name "set-value") (list :set-value (attr e "key") (nav:string-value e)))
                               ((string= name "activate") (list :activate (attr e "key")))
                               ((string= name "set-index")
                                (list :set-index (attr e "key") (parse-integer (attr e "index"))))
                               (t (list :ignore))))))
    (dolist (step plan)
      (case (first step)
        (:gesture
         (destructuring-bind (action context) (rest step)
           (run-operation fm (lambda ()
                               (run-handler fm action (make-fm-event :name "s:gesture" :target action
                                                                     :rctx '() :context context))))))
        ((:set-value :activate :set-index)
         (form-controller-action fm (first step) (second step) (third step)))))
    (scene-next-frame producer)))
