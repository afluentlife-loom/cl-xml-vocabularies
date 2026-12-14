;;; xforms/src/scene-slice.lisp — a live drag's dependency slice (internal record of 2026-11-15 S2).
;;;
;;; What a player needs to compute, on the device and per touch sample, what a
;;; live drag (s:live) changes, with nothing written per gesture: the form is
;;; the controller. For each scene item whose s:live names "drag", and each
;;; PlaneSensor or CylinderSensor whose s:live is "true" (internal record of 2026-11-26):
;;;   - the WRITES: its drag ending's action (a sensor's s:ending), when every action in it is a
;;;     setvalue, as each setvalue's ref and value expressions, with the
;;;     item's repeat-item node (what event('s:item') is); a PlaneSensor's
;;;     twice, through the s:track alias (decision of 2026-11-26, DEPRECATED): for the
;;;     sensor, event('s:x') and event('s:y') read as its trackPoint, and for
;;;     its parent, the write a player reading s:track keys, trackPoint read
;;;     from $event-x and $event-y (SCENE-TRACK-ALIAS-EXPRESSION);
;;;   - the READS: every scene item attribute, an IR host binding's AVT, whose
;;;     expressions read an instance those writes touch, with its context node
;;;     (the producer's own traversal, AUTHORED-SCENE, records them);
;;;   - the INSTANCES those touch, serialized.
;;; Expressions are rewritten for a plain XPath 3.1 engine: instance('N')
;;; becomes $instance-N (the instance's root element), event('s:N') becomes
;;; $event-N; any other XForms function refuses the item (its attributes stay
;;; the producer's). current() stays: it is the context node, which the device
;;; binds. A node is named by its instance and an XPath from that instance's
;;; root element, by position.

(in-package #:cl-xml-vocabularies-xforms)

(defparameter +slice-xforms-functions+
  '("boolean-from-string" "is-card-number" "avg" "min" "max" "count-non-empty" "index" "power" "random"
    "compare" "property" "digest" "hmac" "local-date" "local-dateTime" "now" "days-from-date"
    "days-to-date" "seconds-from-dateTime" "seconds-to-dateTime" "seconds" "months" "choose"
    "context" "event" "instance" "id")
  "XForms 1.1 functions (§7): after the rewrite, a call to one refuses the item.
   avg, min and max among them: XForms's (§7.7, over a node-set) shadow
   XPath's of the same name, so a plain XPath engine would compute another
   value (internal record of 2026-11-16: min((100, 50)) is NaN to the producer, 50 to fn:min).")

(defun slice-rewrite (expr)
  "EXPR for a plain XPath 3.1 engine: instance('N') as $instance-N, event('s:N')
   as $event-N (N an NCName's letters, digits, hyphens and underscores: an
   X3D output, event('s:trackPoint_changed'), as $event-trackPoint_changed;
   internal record of 2026-11-26). (values TEXT INSTANCES REFUSED): INSTANCES the names it reads,
   REFUSED the first XForms function still called, or NIL."
  (let* ((instances '())
         (text (cl-ppcre:regex-replace-all
                "(?<![-\\w$:])instance\\s*\\(\\s*['\"]([^'\"]+)['\"]\\s*\\)" expr
                (lambda (match name) (declare (ignore match))
                  (pushnew name instances :test #'string=)
                  (format nil "$instance-~a" name))
                :simple-calls t))
         (text (cl-ppcre:regex-replace-all
                "(?<![-\\w$:])event\\s*\\(\\s*['\"]s:([A-Za-z][-A-Za-z0-9_]*)['\"]\\s*\\)" text
                (lambda (match name) (declare (ignore match)) (format nil "$event-~a" name))
                :simple-calls t))
         (refused (loop for f in +slice-xforms-functions+
                        when (cl-ppcre:scan (format nil "(?<![-\\w$:])~a\\s*\\(" (cl-ppcre:quote-meta-chars f)) text)
                          return f)))
    (values text (nreverse instances) refused)))

(defun slice-node-path (fm node)
  "NODE as (values INSTANCE-ID PATH): PATH an XPath from the instance's root
   element, by position (\".\" the root itself, *[k] a child element, @NAME an
   attribute); NIL when NODE lies in no instance."
  (let ((inst (node-instance fm node)))
    (when inst
      (labels ((step-of (n)
                 (case (nav:node-type n)
                   (:attribute (format nil "@~a" (nav:local-name n)))
                   (t (format nil "*[~d]"
                              (1+ (count-if (lambda (s) (eq (nav:node-type s) :element))
                                            (subseq (nav:child-nodes (nav:parent-node n))
                                                    0 (position n (nav:child-nodes (nav:parent-node n))))))))))
               (root-element-p (n)
                 (let ((p (nav:parent-node n)))
                   (and (eq (nav:node-type n) :element) (or (null p) (eq (nav:node-type p) :document))))))
        (let ((steps '()))
          (loop for n = node then (nav:parent-node n)
                until (or (null n) (root-element-p n))
                do (push (step-of n) steps))
          (values (fm-instance-id inst)
                  (if steps (format nil "~{~a~^/~}" steps) ".")))))))

(defun scene-drag-slice (producer)
  "PRODUCER's live-drag dependency slice, as XML text (the file header says
   what it holds), at the producer's revision. A form with no authored scene,
   or no s:live drag, gives a slice with nothing in it."
  (let* ((fm (scene-producer-fm producer))
         (substrate (scene-producer-substrate producer))
         (sink (list nil))
         (scene (and substrate (let ((*scene-host-sink* sink)) (authored-scene fm substrate))))
         (writes '()) (reads '()) (refused '()) (written '()) (needed '()))
    (flet ((a (attrs k) (cdr (assoc k attrs :test #'string=)))
           (node-ref (node)
             (multiple-value-bind (inst path) (slice-node-path fm node)
               (when inst (pushnew inst needed :test #'string=))
               (cons inst path))))
      ;; the writes: each live drag's ending, when it is setvalues only
      (dolist (item scene)
        (destructuring-bind (id parent local attrs text) item
          (declare (ignore text))
          (let* ((live (uiop:split-string (or (a attrs "s:live") "")))
                 ;; a live drag's ending, or a live drag sensor's (internal record of 2026-11-26:
                 ;; s:live "true" on a PlaneSensor or CylinderSensor)
                 (ending (if (member local '("s:PlaneSensor" "s:CylinderSensor") :test #'string=)
                             (and (equal (a attrs "s:live") "true") (a attrs "s:ending"))
                             (and (member "drag" live :test #'string=) (a attrs "s:drag")))))
            (when ending
              (let* ((action (handler-case (scene-ending-action fm ending) (error () nil)))
                     (sets (and action (if (string= (attr action "kind") "setvalue")
                                           (list action)
                                           (child-actions action)))))
                (cond ((or (null sets) (notevery (lambda (s) (string= (attr s "kind") "setvalue")) sets))
                       (push (list id (format nil "the ending ~a is not setvalues alone" ending)) refused))
                      (t
                       (let ((entries
                               (loop for s in sets
                                     for ref = (attr s "ref")
                                     for value = (action-expression s "value")
                                     collect (multiple-value-bind (r ri rr) (slice-rewrite ref)
                                               (multiple-value-bind (v vi vr) (if value (slice-rewrite value) (values nil nil nil))
                                                 (declare (ignore vi))
                                                 (when (or rr vr) (return nil))
                                                 (dolist (i ri) (pushnew i written :test #'string=))
                                                 (list r v (or (attr s "text") "")
                                                       (node-ref (in-scope-context fm s '()))))))))
                         (if entries
                             ;; the item's repeat-item node, event('s:item');
                             ;; none for an item in no repeat (a control's
                             ;; face: internal record of 2026-11-16), whose gesture sends none
                             (let ((item (let ((n (handler-case (scene-id-item-node fm id) (scene-event-refused () nil))))
                                           (if n (node-ref n) (cons "" ""))))
                                   (alias (lambda (direction)
                                            (mapcar (lambda (e)
                                                      (list* (scene-track-alias-expression (first e) direction)
                                                             (and (second e) (scene-track-alias-expression (second e) direction))
                                                             (cddr e)))
                                                    entries))))
                               (if (string= local "s:PlaneSensor")
                                   ;; the s:track alias (decision of 2026-11-26): the
                                   ;; sensor's write, s:x and s:y read as its
                                   ;; trackPoint, and, DEPRECATED, its
                                   ;; parent's, as an s:track player keys it
                                   (progn
                                     (push (list parent ending item (funcall alias :track)) writes)
                                     (push (list id ending item (funcall alias :sensor)) writes))
                                   (push (list id ending item entries) writes)))
                             (push (list id (format nil "the ending ~a calls an XForms function" ending)) refused))))))))))
      ;; the reads: each item attribute whose expressions read a written instance
      (dolist (rec (car sink))
        (destructuring-bind (id host rctx) rec
          (let ((context (in-scope-context fm host rctx)))
            (dolist (avt (named-children host "avt"))
              (let ((parts '()) (reads-written nil) (bad nil) (read-insts '()))
                (dolist (part (element-children avt))
                  (if (string= (ir-name part) "literal")
                      (push (list :literal (attr part "text")) parts)
                      (multiple-value-bind (text insts r) (slice-rewrite (attr part "expr"))
                        (when r (setf bad r))
                        (when (intersection insts written :test #'string=) (setf reads-written t))
                        (setf read-insts (union read-insts insts :test #'string=))
                        (push (list :expr text) parts))))
                (when reads-written
                  (if bad
                      (push (list id (format nil "~a calls ~a()" (attr avt "name") bad)) refused)
                      (progn
                        (dolist (i read-insts) (pushnew i needed :test #'string=))
                        (push (list id (attr avt "name") (node-ref context) (nreverse parts)) reads)))))))))
      (with-output-to-string (out)
        (format out "<slice xmlns=\"~a\" revision=\"~d\">" +scene-namespace-uri+ (scene-producer-revision producer))
        (dolist (m (form-model-models fm))
          (dolist (inst (fm-model-instances m))
            (when (member (fm-instance-id inst) needed :test #'string=)
              (let ((root (find-if (lambda (n) (eq (nav:node-type n) :element))
                                   (nav:child-nodes (fm-instance-document inst)))))
                (format out "<instance id=\"~a\">~a</instance>"
                        (scene-escape (fm-instance-id inst) t)
                        (scene-escape (fm-string fm "serialize(.)" root) nil))))))
        (dolist (w (reverse writes))
          (destructuring-bind (id ending (inst . path) entries) w
            (format out "<write item=\"~a\" ending=\"~a\" item-instance=\"~a\" item-path=\"~a\">"
                    (scene-escape id t) (scene-escape ending t) (scene-escape inst t) (scene-escape path t))
            (dolist (e entries)
              (destructuring-bind (ref value text (cinst . cpath)) e
                (format out "<set ref=\"~a\"~@[ value=\"~a\"~] text=\"~a\" context-instance=\"~a\" context=\"~a\"/>"
                        (scene-escape ref t) (and value (scene-escape value t)) (scene-escape text t)
                        (scene-escape cinst t) (scene-escape cpath t))))
            (format out "</write>")))
        (dolist (r (reverse reads))
          (destructuring-bind (id name (cinst . cpath) parts) r
            (format out "<read item=\"~a\" name=\"~a\" context-instance=\"~a\" context=\"~a\">"
                    (scene-escape id t) (scene-escape name t) (scene-escape cinst t) (scene-escape cpath t))
            (dolist (p parts)
              (format out (if (eq (first p) :literal) "<literal>~a</literal>" "<expr>~a</expr>")
                      (scene-escape (second p) nil)))
            (format out "</read>")))
        (dolist (r (reverse refused))
          (format out "<refused item=\"~a\" reason=\"~a\"/>" (scene-escape (first r) t) (scene-escape (second r) t)))
        (format out "</slice>")))))
