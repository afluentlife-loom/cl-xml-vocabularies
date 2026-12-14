;;;; xforms/src/scene-sensors.lisp — X3D's pointing-device sensors in the
;;;; headless player (internal record of 2026-11-26, decision of 2026-11-26; ISO/IEC 19775-1:2023 clause
;;;; 20): the scene's gesture vocabulary, a VIEW MODEL and never a renderer.
;;;;
;;;; A sensor is an item of the player's tree named s:TouchSensor,
;;;; s:PlaneSensor or s:CylinderSensor (scene-delta.rnc), a child of the item
;;;; whose geometry it senses: that item's and its descendants'. The player
;;;; takes POINTER SAMPLES — down, move, up; a point in the scene root's user
;;;; space; the item the platform's own hit test found under it (the hit
;;;; test is the platform's; the rules start from what it hit); the time in
;;;; seconds; the touches down — and answers with RECORDS, one per sensor a
;;;; sample reaches, named by the sensor's outputs. A record the player SENDS
;;;; is a gesture to the sensor's s:ending, its outputs the `with's the
;;;; action's event() reads (SCENE-SENSOR-EVENTS). No ROUTE: the outputs are
;;;; XForms event context.
;;;;
;;;; THE RULES, each its own function, so each can be falsified alone:
;;;; - ACTIVATION (20.2.1): a down activates the lowest enabled sensors above
;;;;   the geometry touched — the nearest item, from the hit item up, with an
;;;;   enabled sensor among its children; siblings tied for lowest activate
;;;;   together. Not the player's own order (SENSOR-ACTIVATION).
;;;; - THE GRAB: the active sensors take every further sample until the
;;;;   release, wherever it falls; no other sensor activates meanwhile
;;;;   (SENSOR-GRABBED).
;;;; - A TouchSensor's touchTime only when the release is still over its
;;;;   geometry: a press that slides off is a miss (SENSOR-TOUCH-TIME-P).
;;;; - PlaneSensor (20.4.2): trackPoint_changed the point in the sensor's
;;;;   plane, unclamped (SENSOR-TRACK-POINT); translation_changed the point
;;;;   less the activation's hit point, plus offset, each axis clamped to
;;;;   minPosition..maxPosition when min is not above max (SENSOR-CLAMP) — so
;;;;   min equal to max on one axis is a line sensor.
;;;; - CylinderSensor (20.4.1): in the scene's plane its axis is the plane's
;;;;   normal, facing the viewer, so it is always in disk mode;
;;;;   rotation_changed the turn about "0 0 1" since the activation plus
;;;;   offset, clamped to minAngle..maxAngle when min is not above max. THIS
;;;;   PLAN'S READING, not the clause's words: the turn is followed sample to
;;;;   sample, each step taken the short way round (SENSOR-TURN-DELTA), so a
;;;;   turn through atan2's wrap does not jump.
;;;; - autoOffset (both drag sensors): at the release, offset becomes the
;;;;   last translation or rotation (SENSOR-RELEASE-OFFSET).
;;;; THE PLANE (this plan's reading): a sensor computes in its parent item's
;;;; user space — the SVG 1.1 §7.6 transforms of the item and every ancestor
;;;; composed, then inverted — z 0, y down as SVG has it, so an angle grows
;;;; clockwise on the screen.
;;;; THE TWO EXTENSIONS, in X3D's style and kept to these: s:activeTime
;;;; (SFTime: when isActive became TRUE, so a hold is touchTime less
;;;; activeTime) and s:touchCount (SFInt32: the most touches down during the
;;;; activation). Every record carries both.
;;;; WHAT IS SENT: a TouchSensor's record at a release with touchTime, and no
;;;; other; a drag sensor's at its release, and at every sample while active
;;;; when its s:live is "true".
;;;; THE READINGS (decision of 2026-11-26): each of internal record of 2026-11-26's F3 readings is cited at
;;;; its rule — SCENE-LOCAL-POINT (the plane), +SENSOR-FIELD-DEFAULTS+ (the
;;;; cylinder), SENSOR-TURN-DELTA (the turn), SENSOR-OVER-P (the shape),
;;;; SENSOR-TOUCH-TIME-P (the touch) — as the clause's or as the engine's
;;;; stated reading, by clause number: clause 20 is not tracked under specs/
;;;; (its page states no copying terms; internal record of 2026-11-26), so nothing is quoted.

(in-package #:cl-xml-vocabularies-xforms)

(defparameter +sensor-field-defaults+
  '(("TouchSensor" ("s:enabled" . "true"))
    ("PlaneSensor" ("s:enabled" . "true") ("s:autoOffset" . "true") ("s:offset" . "0 0 0")
     ("s:minPosition" . "0 0") ("s:maxPosition" . "-1 -1") ("s:live" . "false"))
    ("CylinderSensor" ("s:enabled" . "true") ("s:autoOffset" . "true") ("s:offset" . "0")
     ("s:minAngle" . "0") ("s:maxAngle" . "-1") ("s:live" . "false")))
  "Each sensor node's fields the rules read, with their defaults as ISO/IEC
   19775-1:2023 clause 20 gives them (s:live is the scene's: internal record of 2026-11-26). A
   default maxPosition below minPosition, and maxAngle below minAngle, leave
   the sensor unclamped. CylinderSensor's diskAngle is read by no rule: in
   the scene's plane the sensor is always in disk mode. Decision of 2026-11-26, THE
   CYLINDER: its axis \"0 0 1\", the plane's normal, is the engine's stated
   reading — ISO/IEC 19775-1:2023 20.4.1 aligns the cylinder with the local
   Y axis as axisRotation turns it, and axisRotation is not mirrored; given
   that axis, always disk mode is the clause's own rule (20.4.1: the disk
   when the bearing's initial angle to the axis is below diskAngle, and a
   bearing along the plane's normal makes that angle 0), so diskAngle and
   axisRotation are read by no rule.")

(defstruct (sensor-state (:copier nil))
  "What the player holds for one sensor between samples: the activation's
   hit point in the sensor's plane (X Y), the offset (a PlaneSensor's three
   numbers, a CylinderSensor's angle) and the field text it was read from,
   the last translation or rotation, the turn so far and the last angle (a
   CylinderSensor's), activeTime, the most touches down, and isOver."
  hit offset offset-text last (turn 0d0) angle (active-time 0d0) (touches 0) over)

(defun sensor-field (node name)
  "The field NAME (\"s:offset\") of the sensor NODE (a SCENE-NODE): its
   attribute, else its default (+SENSOR-FIELD-DEFAULTS+)."
  (or (cdr (assoc name (scene-node-attrs node) :test #'string=))
      (cdr (assoc name (rest (assoc (subseq (scene-node-name node) 2) +sensor-field-defaults+ :test #'string=))
                  :test #'string=))))

(defun sensor-numbers (text)
  "TEXT's numbers, separated by white space or commas (an X3D vector field,
   an SVG transform's arguments), as double-floats."
  (loop for tok in (cl-ppcre:split "[\\s,]+" (string-trim '(#\Space #\Tab #\Newline #\Return) (or text "")))
        unless (string= tok "")
          collect (let ((*read-eval* nil) (*read-default-float-format* 'double-float))
                    (if (cl-ppcre:scan "^[-+]?(\\d+\\.?\\d*|\\.\\d+)([eE][-+]?\\d+)?$" tok)
                        (coerce (read-from-string tok) 'double-float)
                        (error "not a number: ~s" tok)))))

(defun sensor-number-text (x)
  "X as an output field writes it: an integral value without a fraction
   (\"100\", \"0\"), any other as the shortest decimal that reads back."
  (let ((d (coerce x 'double-float)))
    (if (and (= d (fround d)) (< (abs d) 1d15))
        (format nil "~d" (round d))
        (let ((*read-default-float-format* 'double-float)) (prin1-to-string d)))))

(defun svg-matrix-multiply (m n)
  "The affine matrix M after N, each (A B C D E F) as SVG 1.1 §7.4 writes one:
   applying the product is applying N, then M."
  (destructuring-bind (a1 b1 c1 d1 e1 f1) m
    (destructuring-bind (a2 b2 c2 d2 e2 f2) n
      (list (+ (* a1 a2) (* c1 b2)) (+ (* b1 a2) (* d1 b2))
            (+ (* a1 c2) (* c1 d2)) (+ (* b1 c2) (* d1 d2))
            (+ (* a1 e2) (* c1 f2) e1) (+ (* b1 e2) (* d1 f2) f1)))))

(defun svg-transform-matrix (text)
  "The transform attribute TEXT (SVG 1.1 §7.6: matrix, translate, scale,
   rotate, skewX, skewY, applied right to left) as one matrix (A B C D E F);
   none, the identity."
  (let ((m (list 1d0 0d0 0d0 1d0 0d0 0d0)))
    (cl-ppcre:do-register-groups (name args)
        ("(matrix|translate|scale|rotate|skewX|skewY)\\s*\\(([^)]*)\\)" (or text ""))
      (let* ((v (sensor-numbers args))
             (rad (lambda (deg) (* deg (/ pi 180d0))))
             (step (cond ((string= name "matrix") v)
                         ((string= name "translate") (list 1d0 0d0 0d0 1d0 (first v) (or (second v) 0d0)))
                         ((string= name "scale") (list (first v) 0d0 0d0 (or (second v) (first v)) 0d0 0d0))
                         ((string= name "rotate")
                          (let* ((r (funcall rad (first v)))
                                 (rot (list (cos r) (sin r) (- (sin r)) (cos r) 0d0 0d0)))
                            (if (third v)
                                (svg-matrix-multiply
                                 (list 1d0 0d0 0d0 1d0 (second v) (third v))
                                 (svg-matrix-multiply rot (list 1d0 0d0 0d0 1d0 (- (second v)) (- (third v)))))
                                rot)))
                         ((string= name "skewX") (list 1d0 0d0 (tan (funcall rad (first v))) 1d0 0d0 0d0))
                         (t (list 1d0 (tan (funcall rad (first v))) 0d0 1d0 0d0 0d0)))))
        (setf m (svg-matrix-multiply m step))))
    m))

(defun scene-local-point (player id x y)
  "The scene root's point (X Y) in the user space of PLAYER's item ID: the
   transforms of ID and of each of its ancestors composed (SVG 1.1 §7.5), the
   product inverted, as (LX LY). Decision of 2026-11-26, THE PLANE: that a
   PlaneSensor tracks in a plane parallel to its local system's Z=0 plane
   is the clause's (ISO/IEC 19775-1:2023 20.4.2); that the plane is the
   scene's, y down as SVG has it, so an angle grows clockwise on the
   screen, is the engine's stated reading: clause 20 says nothing of a
   screen's axes."
  (let ((m (list 1d0 0d0 0d0 1d0 0d0 0d0)) (nodes (scene-player-nodes player)))
    (loop for i = id then (scene-node-parent (gethash i nodes))
          while i
          do (setf m (svg-matrix-multiply
                      (svg-transform-matrix (cdr (assoc "transform" (scene-node-attrs (gethash i nodes)) :test #'string=)))
                      m)))
    (destructuring-bind (a b c d e f) m
      (let ((det (- (* a d) (* b c))) (x0 (- x e)) (y0 (- y f)))
        (list (/ (- (* d x0) (* c y0)) det) (/ (- (* a y0) (* b x0)) det))))))

(defun scene-sensor-p (node)
  "Is NODE (a SCENE-NODE) one of the scene's pointing-device sensors?"
  (and node (member (scene-node-name node) '("s:TouchSensor" "s:PlaneSensor" "s:CylinderSensor") :test #'string=)))

(defun sensor-activation (player hit)
  "The ids of the sensors a down on the item HIT activates (ISO/IEC
   19775-1:2023 20.2.1): from HIT up through its ancestors, the first item
   with an enabled sensor among its children gives all of them, siblings
   tied for lowest activating together, in document order; NIL when no item
   above HIT has one."
  (let ((nodes (scene-player-nodes player)))
    (loop for i = hit then (scene-node-parent (gethash i nodes))
          while (and i (gethash i nodes))
          do (let ((found (remove-if-not (lambda (c)
                                           (let ((n (gethash c nodes)))
                                             (and (scene-sensor-p n) (string/= (sensor-field n "s:enabled") "false"))))
                                         (scene-node-children (gethash i nodes)))))
               (when found (return found))))))

(defun sensor-grabbed (player hit)
  "The sensors a move or a release on HIT goes to: the active ones, wherever
   HIT is — an active sensor grabs every sample until the release (ISO/IEC
   19775-1:2023 20.2.1), and no other activates meanwhile."
  (declare (ignore hit))
  (scene-player-active player))

(defun sensor-over-p (player sensor hit)
  "isOver: is the item HIT the geometry SENSOR senses — its parent item or
   one of that item's descendants? Decision of 2026-11-26, THE SHAPE: that a sensor
   may stand inside a single shape and sense it is the engine's stated
   reading — ISO/IEC 19775-1:2023 20.2.1 gives a sensor influence over the
   geometry descended from its parent group, the sensor typically the
   geometry's sibling; the scene reads the parent item, a shape or a group,
   as that group."
  (let* ((nodes (scene-player-nodes player)) (parent (scene-node-parent (gethash sensor nodes))))
    (and hit (loop for i = hit then (scene-node-parent (gethash i nodes))
                   while (and i (gethash i nodes))
                   thereis (equal i parent)))))

(defun sensor-touch-time-p (over)
  "Does a TouchSensor's release generate touchTime? Only when it is still
   OVER the sensor's geometry (ISO/IEC 19775-1:2023 20.4.4): a press that
   slides off is a miss. Decision of 2026-11-26, THE TOUCH: that a TouchSensor's
   record is sent only when touchTime is generated is the engine's stated
   reading — ISO/IEC 19775-1:2023 20.4.4 generates isActive, isOver and
   hitPoint_changed events too, and touchTime when the device was activated
   over the geometry, is still over it and is deactivated; the others are in
   the trace, not sent."
  over)

(defun sensor-clamp (v min max)
  "V clamped to MIN..MAX, or V itself when MIN is above MAX: a drag sensor's
   rule for each axis of translation_changed (20.4.2) and for
   rotation_changed's angle (20.4.1), ISO/IEC 19775-1:2023."
  (if (> min max) v (max min (min max v))))

(defun sensor-track-point (point node)
  "trackPoint_changed for the sensor NODE at POINT (X Y) in its plane: the
   point itself, unclamped, z 0 (ISO/IEC 19775-1:2023 20.4.1, 20.4.2)."
  (declare (ignore node))
  (list (first point) (second point) 0d0))

(defun sensor-turn-delta (angle previous)
  "The step from PREVIOUS to ANGLE (atan2's, -pi..pi) taken the short way
   round, in -pi..pi: a CylinderSensor's turn followed sample to sample, so a
   turn through the wrap does not jump (this plan's reading, internal record of 2026-11-26).
   Decision of 2026-11-26, THE TURN: the engine's stated reading — ISO/IEC
   19775-1:2023 20.4.1 makes rotation_changed the rotation from the initial
   intersection to the new one plus offset, and says nothing of a wrap."
  (let ((d (- angle previous)))
    (cond ((> d pi) (- d (* 2 pi)))
          ((<= d (- pi)) (+ d (* 2 pi)))
          (t d))))

(defun sensor-release-offset (node state)
  "At a drag sensor's release, autoOffset TRUE makes its offset the last
   translation or rotation (ISO/IEC 19775-1:2023 20.4.1, 20.4.2); FALSE
   leaves it."
  (when (and (string= (sensor-field node "s:autoOffset") "true") (sensor-state-last state))
    (setf (sensor-state-offset state) (sensor-state-last state))))

(defun sensor-record (player id phase x y hit time touches)
  "The record of the sensor ID at one pointer sample (PHASE :down, :move or
   :up at the root's X Y over the item HIT, at TIME seconds with TOUCHES
   down), PLAYER's state for it updated: a plist — :sensor ID, :node (its X3D
   name), :ending, :phase, :outputs (an alist of output name, \"s:isActive\"
   ..., to its value as the field is written), :send (is it sent to the
   ending?) and :miss (a TouchSensor released off its geometry)."
  (let* ((node (gethash id (scene-player-nodes player)))
         (kind (subseq (scene-node-name node) 2))
         (state (or (gethash id (scene-player-sensors player))
                    (setf (gethash id (scene-player-sensors player)) (make-sensor-state))))
         (p (scene-local-point player (scene-node-parent node) x y))
         (over (sensor-over-p player id hit))
         (up (eq phase :up))
         (outputs '())
         (touch-time nil))
    (flet ((out (name value) (push (cons (format nil "s:~a" name) value) outputs))
           (vec (v) (format nil "~{~a~^ ~}" (mapcar #'sensor-number-text v))))
      ;; the offset: the field's, until autoOffset moves it, and the field's
      ;; again whenever a frame changes the field
      (let ((text (sensor-field node "s:offset")))
        (when (and text (not (equal text (sensor-state-offset-text state))))
          (setf (sensor-state-offset-text state) text
                (sensor-state-offset state) (if (string= kind "CylinderSensor")
                                                (first (sensor-numbers text))
                                                (sensor-numbers text)))))
      (when (eq phase :down)
        (setf (sensor-state-hit state) p (sensor-state-active-time state) time
              (sensor-state-touches state) 0 (sensor-state-turn state) 0d0
              (sensor-state-angle state) (atan (second p) (first p)) (sensor-state-last state) nil))
      (setf (sensor-state-touches state) (max touches (sensor-state-touches state))
            (sensor-state-over state) over)
      (out "isActive" (if up "false" "true"))
      (out "isOver" (if over "true" "false"))
      (cond ((string= kind "TouchSensor")
             (when over (out "hitPoint_changed" (vec (list (first p) (second p) 0d0))))
             (when (and up (sensor-touch-time-p over))
               (setf touch-time t)
               (out "touchTime" (sensor-number-text time))))
            ((string= kind "PlaneSensor")
             (destructuring-bind (ox oy oz) (sensor-state-offset state)
               (destructuring-bind (minx miny) (sensor-numbers (sensor-field node "s:minPosition"))
                 (destructuring-bind (maxx maxy) (sensor-numbers (sensor-field node "s:maxPosition"))
                   (let ((tr (list (sensor-clamp (+ (- (first p) (first (sensor-state-hit state))) ox) minx maxx)
                                   (sensor-clamp (+ (- (second p) (second (sensor-state-hit state))) oy) miny maxy)
                                   oz)))
                     (setf (sensor-state-last state) tr)
                     (out "trackPoint_changed" (vec (sensor-track-point p node)))
                     (out "translation_changed" (vec tr)))))))
            (t
             (let ((a (atan (second p) (first p))))
               (incf (sensor-state-turn state) (sensor-turn-delta a (sensor-state-angle state)))
               (setf (sensor-state-angle state) a)
               (let ((rot (sensor-clamp (+ (sensor-state-turn state) (sensor-state-offset state))
                                        (first (sensor-numbers (sensor-field node "s:minAngle")))
                                        (first (sensor-numbers (sensor-field node "s:maxAngle"))))))
                 (setf (sensor-state-last state) rot)
                 (out "trackPoint_changed" (vec (sensor-track-point p node)))
                 (out "rotation_changed" (vec (list 0d0 0d0 1d0 rot)))))))
      (push (cons "s:activeTime" (sensor-number-text (sensor-state-active-time state))) outputs)
      (push (cons "s:touchCount" (format nil "~d" (sensor-state-touches state))) outputs)
      (when (and up (string/= kind "TouchSensor")) (sensor-release-offset node state))
      (list :sensor id :node kind :ending (sensor-field node "s:ending") :phase phase
            :outputs (nreverse outputs)
            :send (if (string= kind "TouchSensor")
                      touch-time
                      (or up (string= (sensor-field node "s:live") "true")))
            :miss (and up (string= kind "TouchSensor") (not touch-time))))))

(defun scene-player-pointer (player phase x y &key hit (time 0) (touches 1))
  "One pointer sample to PLAYER: PHASE :down, :move or :up, at (X Y) in the
   scene root's user space, over the item HIT (the platform's hit test; NIL
   for none), at TIME seconds, with TOUCHES down. The records of the sensors
   it reaches (SENSOR-RECORD), in document order: a down with none active
   activates by 20.2.1 (SENSOR-ACTIVATION); any other sample — a further
   touch's down among them — goes to the active sensors (SENSOR-GRABBED),
   and an up releases them."
  (let* ((activating (and (eq phase :down) (null (scene-player-active player))))
         (ids (if activating
                  (setf (scene-player-active player) (sensor-activation player hit))
                  (sensor-grabbed player hit)))
         (records (loop for id in ids
                        when (gethash id (scene-player-nodes player))
                          collect (sensor-record player id (cond (activating :down) ((eq phase :up) :up) (t :move))
                                                 (coerce x 'double-float) (coerce y 'double-float)
                                                 hit (coerce time 'double-float) touches))))
    (when (eq phase :up) (setf (scene-player-active player) '()))
    records))

(defun scene-sensor-events (records revision)
  "RECORDS' sent ones as an events document (scene-delta.rnc) after
   REVISION: one gesture each, its ending the sensor's s:ending, its target
   the sensor, its `with's the record's outputs — what a handler's
   event('s:NAME') reads (SCENE-HANDLE-EVENTS). NIL when none is sent."
  (let ((sent (remove-if-not (lambda (r) (getf r :send)) records)))
    (when sent
      (with-output-to-string (o)
        (format o "<events xmlns=\"~a\" after-revision=\"~d\">" +scene-namespace-uri+ revision)
        (dolist (r sent)
          (format o "<gesture ending=\"~a\" target=\"~a\">"
                  (scene-escape (getf r :ending) t) (scene-escape (getf r :sensor) t))
          (loop for (name . value) in (getf r :outputs)
                do (format o "<with name=\"~a\" value=\"~a\"/>" (scene-escape name t) (scene-escape value t)))
          (write-string "</gesture>" o))
        (write-string "</events>" o)))))

(defun scene-sensor-trace (player samples)
  "SAMPLES — each (PHASE X Y &key HIT TIME TOUCHES), SCENE-PLAYER-POINTER's
   arguments — given to PLAYER in order, as the trace's lines: one per
   sample, \"> PHASE X Y hit=HIT t=TIME touches=N\", then one per record,
   \"< SENSOR NODE PHASE sent|kept|miss NAME=VALUE | ...\", its outputs in
   their order. The golden trace the ports and the device players are held
   to (internal record of 2026-11-26)."
  (loop for sample in samples
        append (destructuring-bind (phase x y &key hit (time 0) (touches 1)) sample
                 (cons (format nil "> ~(~a~) ~a ~a hit=~a t=~a touches=~d" phase
                               (sensor-number-text x) (sensor-number-text y) (or hit "-")
                               (sensor-number-text time) touches)
                       (loop for r in (scene-player-pointer player phase x y :hit hit :time time :touches touches)
                             collect (format nil "< ~a ~a ~(~a~) ~a ~{~a~^ | ~}"
                                             (getf r :sensor) (getf r :node) (getf r :phase)
                                             (cond ((getf r :send) "sent") ((getf r :miss) "miss") (t "kept"))
                                             (loop for (name . value) in (getf r :outputs)
                                                   collect (format nil "~a=~a" (subseq name 2) value))))))))
