;;;; xforms/test/xsc7-scene-sensors.lisp — XSC7 (internal record of 2026-11-26, decision of 2026-11-26): X3D's
;;;; pointing-device sensors (ISO/IEC 19775-1:2023 clause 20) in the scene
;;;; grammar and the headless player (scene-sensors.lisp). One cell per
;;;; rule — activation by 20.2.1, its ties, the grab, a slide-off's miss,
;;;; clamping, an unclamped axis, autoOffset, the unclamped trackPoint, the
;;;; turn across the wrap — and per sensor; the knob's and the rocker's
;;;; shapes as cells only; the two extensions; the producer reading the
;;;; outputs as event context; the golden trace.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xsc7-scene+
  (concatenate
   'string
   "<insert><svg:svg s:id=\"scene\"/></insert>"
   ;; activation: a TouchSensor over a group holding a PlaneSensor
   "<insert parent=\"scene\"><svg:g s:id=\"outer\"/></insert>"
   "<insert parent=\"outer\"><s:TouchSensor s:id=\"ts-outer\" s:ending=\"tap-outer\"/></insert>"
   "<insert parent=\"outer\"><svg:g s:id=\"inner\"/></insert>"
   "<insert parent=\"inner\"><s:PlaneSensor s:id=\"ps-inner\" s:ending=\"drag-inner\" s:autoOffset=\"false\"/></insert>"
   "<insert parent=\"inner\"><svg:rect s:id=\"r1\" width=\"10\" height=\"10\"/></insert>"
   "<insert parent=\"outer\"><svg:rect s:id=\"r2\" x=\"20\" width=\"10\" height=\"10\"/></insert>"
   "<insert parent=\"scene\"><svg:rect s:id=\"r3\" x=\"40\" width=\"10\" height=\"10\"/></insert>"
   ;; a tie: a TouchSensor and a PlaneSensor siblings
   "<insert parent=\"scene\"><svg:g s:id=\"tie\"/></insert>"
   "<insert parent=\"tie\"><s:TouchSensor s:id=\"tie-touch\" s:ending=\"tie-tap\"/></insert>"
   "<insert parent=\"tie\"><s:PlaneSensor s:id=\"tie-plane\" s:ending=\"tie-drag\"/></insert>"
   "<insert parent=\"tie\"><svg:rect s:id=\"rt\" y=\"20\" width=\"10\" height=\"10\"/></insert>"
   ;; a button, and an item under no sensor to slide off onto
   "<insert parent=\"scene\"><svg:g s:id=\"btn\"/></insert>"
   "<insert parent=\"btn\"><s:TouchSensor s:id=\"ts-btn\" s:ending=\"press\" s:description=\"Go\"/></insert>"
   "<insert parent=\"btn\"><svg:rect s:id=\"rb\" y=\"40\" width=\"10\" height=\"10\"/></insert>"
   "<insert parent=\"scene\"><svg:rect s:id=\"away\" y=\"60\" width=\"10\" height=\"10\"/></insert>"
   ;; a line sensor, an axis left free, autoOffset on and off
   "<insert parent=\"scene\"><svg:g s:id=\"line\"/></insert>"
   "<insert parent=\"line\"><s:PlaneSensor s:id=\"ps-line\" s:ending=\"slide\" s:autoOffset=\"false\" s:minPosition=\"0 0\" s:maxPosition=\"0 200\"/></insert>"
   "<insert parent=\"line\"><svg:rect s:id=\"rl\" width=\"10\" height=\"200\"/></insert>"
   "<insert parent=\"scene\"><svg:g s:id=\"free\"/></insert>"
   "<insert parent=\"free\"><s:PlaneSensor s:id=\"ps-free\" s:ending=\"slide\" s:autoOffset=\"false\" s:minPosition=\"1 0\" s:maxPosition=\"0 200\"/></insert>"
   "<insert parent=\"free\"><svg:rect s:id=\"rf\" width=\"10\" height=\"200\"/></insert>"
   "<insert parent=\"scene\"><svg:g s:id=\"off\"/></insert>"
   "<insert parent=\"off\"><s:PlaneSensor s:id=\"ps-off\" s:ending=\"slide\"/></insert>"
   "<insert parent=\"off\"><svg:rect s:id=\"ro\" width=\"10\" height=\"10\"/></insert>"
   "<insert parent=\"scene\"><svg:g s:id=\"nooff\"/></insert>"
   "<insert parent=\"nooff\"><s:PlaneSensor s:id=\"ps-nooff\" s:ending=\"slide\" s:autoOffset=\"false\"/></insert>"
   "<insert parent=\"nooff\"><svg:rect s:id=\"rn\" width=\"10\" height=\"10\"/></insert>"
   ;; the knob's shape: a CylinderSensor about a group's origin, free and clamped
   "<insert parent=\"scene\"><svg:g s:id=\"knob\" transform=\"translate(100 100)\"/></insert>"
   "<insert parent=\"knob\"><s:CylinderSensor s:id=\"cs-knob\" s:ending=\"turn\" s:live=\"true\"/></insert>"
   "<insert parent=\"knob\"><svg:circle s:id=\"rk\" r=\"60\"/></insert>"
   "<insert parent=\"scene\"><svg:g s:id=\"knob2\" transform=\"translate(100 100)\"/></insert>"
   "<insert parent=\"knob2\"><s:CylinderSensor s:id=\"cs-clamped\" s:ending=\"turn\" s:minAngle=\"0\" s:maxAngle=\"0.1\"/></insert>"
   "<insert parent=\"knob2\"><svg:circle s:id=\"rk2\" r=\"60\"/></insert>"
   ;; the rocker's shape: a TouchSensor on each half
   "<insert parent=\"scene\"><svg:g s:id=\"rocker\"/></insert>"
   "<insert parent=\"rocker\"><svg:g s:id=\"rocker-up\"/></insert>"
   "<insert parent=\"rocker-up\"><s:TouchSensor s:id=\"ts-up\" s:ending=\"rock-up\"/></insert>"
   "<insert parent=\"rocker-up\"><svg:path s:id=\"paddle-up\" d=\"M0 0 H20 V10 H0 Z\"/></insert>"
   "<insert parent=\"rocker\"><svg:g s:id=\"rocker-down\"/></insert>"
   "<insert parent=\"rocker-down\"><s:TouchSensor s:id=\"ts-down\" s:ending=\"rock-down\"/></insert>"
   "<insert parent=\"rocker-down\"><svg:path s:id=\"paddle-down\" d=\"M0 10 H20 V20 H0 Z\"/></insert>")
  "XSC7's scene: every cell's sensors in one frame's inserts, each cell on a
   fresh player.")

(defun xsc7-frame (&optional (inserts +xsc7-scene+))
  "A full frame of revision 0 holding INSERTS."
  (format nil "~a full=\"true\" revision=\"0\">~a</frame>" +xsc6-h+ inserts))

(defun xsc7-run (samples &optional (inserts +xsc7-scene+))
  "SAMPLES, each (PHASE X Y &key HIT TIME TOUCHES), given in order to a
   fresh player holding INSERTS: every record, in order."
  (let ((player (xf:scene-player-apply (xf:make-scene-player) (xsc7-frame inserts))))
    (loop for s in samples
          append (apply #'xf:scene-player-pointer player s))))

(defun xsc7-out (record name)
  "The output NAME (\"translation_changed\") of RECORD, or NIL."
  (cdr (assoc (format nil "s:~a" name) (getf record :outputs) :test #'string=)))

(defun xsc7-sent (records)
  "RECORDS' sent ones as (SENSOR PHASE)."
  (loop for r in records when (getf r :send) collect (list (getf r :sensor) (getf r :phase))))

(defun xsc7-knob-point (degrees)
  "The root's point 50 from the knobs' centre (100 100) at DEGREES, as
   atan2 measures it in the scene's plane (y down)."
  (let ((r (* degrees (/ pi 180))))
    (list (+ 100 (* 50 (cos r))) (+ 100 (* 50 (sin r))))))

(defun xsc7-turn (hit degrees)
  "A turn of the knob HIT through DEGREES (a list): a down at the first, a
   move to each between, an up at the last."
  (loop for d in degrees for i from 0
        collect (append (list (cond ((= i 0) :down) ((= i (1- (length degrees))) :up) (t :move)))
                        (xsc7-knob-point d) (list :hit hit :time i))))

(defun xsc7-angles (records)
  "Each record's rotation_changed angle, rounded to 1e-4 radians."
  (mapcar (lambda (r) (/ (round (* 10000 (fourth (xf::sensor-numbers (xsc7-out r "rotation_changed"))))) 10000))
          records))

(defun xsc7-vocabulary-pins ()
  "(V) The three sensors in a frame, validated by scene-delta.rnc; planted,
   each fault the grammar must refuse."
  (let ((frame (xsc7-frame)))
    (check "xsc7 internal record of 2026-11-26 V: a frame holding TouchSensor, PlaneSensor and CylinderSensor items is valid"
           t (and (xsc1-valid-p frame) t))
    (check "xsc7 internal record of 2026-11-26 V (planted): a misspelt field, s:enabled=\"maybe\", s:live on a TouchSensor, an s:SphereSensor (named, not built) are each invalid"
           '(nil nil nil nil)
           (mapcar (lambda (pair) (and (xsc1-valid-p (cl-ppcre:regex-replace (first pair) frame (second pair))) t))
                   '(("s:minPosition=\"1 0\"" "s:minPositon=\"1 0\"")
                     ("s:ending=\"press\"" "s:ending=\"press\" s:enabled=\"maybe\"")
                     ("s:ending=\"press\"" "s:ending=\"press\" s:live=\"true\"")
                     ("<s:CylinderSensor s:id=\"cs-knob\"" "<s:SphereSensor s:id=\"cs-knob\"")))
           :test #'equal)
    (check "xsc7 internal record of 2026-11-26 V: the headless player folds a sensor as s:NODE, its fields as written"
           1 (cl-ppcre:count-matches "<s:TouchSensor s:description=\"Go\" s:ending=\"press\" s:id=\"ts-btn\"/>"
                                     (xf:scene-player-svg (xf:scene-player-apply (xf:make-scene-player) frame))))))

(defun xsc7-activation-pins ()
  "(A1-A4, G) 20.2.1's activation, its ties, and the grab (ISO/IEC
   19775-1:2023)."
  (flet ((down (hit &optional (inserts +xsc7-scene+))
           (mapcar (lambda (r) (getf r :sensor)) (xsc7-run (list (list :down 0 0 :hit hit)) inserts))))
    (check "xsc7 internal record of 2026-11-26 A1: a down activates the lowest enabled sensor above the geometry: on r1 the inner PlaneSensor, not the outer TouchSensor; on r2 the outer"
           '(("ps-inner") ("ts-outer"))
           (list (down "r1") (down "r2"))
           :test #'equal)
    (check "xsc7 internal record of 2026-11-26 A2: the inner sensor disabled, the outer activates"
           '("ts-outer")
           (down "r1" (cl-ppcre:regex-replace "s:id=\"ps-inner\"" +xsc7-scene+ "s:id=\"ps-inner\" s:enabled=\"false\""))
           :test #'equal)
    (check "xsc7 internal record of 2026-11-26 A3: siblings tied for lowest activate together, and both report at the release"
           '(("tie-touch" "tie-plane") (("tie-touch" :up) ("tie-plane" :up)))
           (let ((records (xsc7-run '((:down 0 20 :hit "rt") (:up 0 20 :hit "rt" :time 1)))))
             (list (loop for r in records when (eq (getf r :phase) :down) collect (getf r :sensor))
                   (xsc7-sent records)))
           :test #'equal)
    (check "xsc7 internal record of 2026-11-26 A4: geometry under no sensor activates none"
           nil (down "r3"))
    (check "xsc7 internal record of 2026-11-26 G: an active PlaneSensor dragged over another sensor's geometry takes every sample; the other activates only at a new down"
           '(("ps-inner" "ps-inner" "ps-inner" "ts-outer" "ts-outer") (("ps-inner" :up) ("ts-outer" :up)))
           (let ((records (xsc7-run '((:down 0 0 :hit "r1") (:move 25 0 :hit "r2") (:up 25 0 :hit "r2")
                                      (:down 25 0 :hit "r2") (:up 25 0 :hit "r2")))))
             (list (mapcar (lambda (r) (getf r :sensor)) records) (xsc7-sent records)))
           :test #'equal)))

(defun xsc7-touch-pins ()
  "(T, P, X) A TouchSensor's touchTime only on a release over its geometry
   (20.4.4); the rocker's shape; the two extensions."
  (flet ((press (&rest samples)
           (let ((records (xsc7-run samples)))
             (list (xsc7-sent records)
                   (mapcar (lambda (r) (xsc7-out r "touchTime")) (remove-if-not (lambda (r) (getf r :send)) records))
                   (count-if (lambda (r) (getf r :miss)) records)))))
    (check "xsc7 internal record of 2026-11-26 T: pressed and released over its geometry, one record, touchTime the release's time"
           '((("ts-btn" :up)) ("1.5") 0)
           (press '(:down 0 40 :hit "rb" :time 1) '(:up 0 40 :hit "rb" :time 1.5))
           :test #'equal)
    (check "xsc7 internal record of 2026-11-26 T: released off it (a slide-off), no record, a miss"
           '(nil nil 1)
           (press '(:down 0 40 :hit "rb" :time 1) '(:move 0 60 :hit "away" :time 1.2) '(:up 0 60 :hit "away" :time 1.5))
           :test #'equal)
    (check "xsc7 internal record of 2026-11-26 T: moved off and back before the release, one record"
           '((("ts-btn" :up)) ("2") 0)
           (press '(:down 0 40 :hit "rb" :time 1) '(:move 0 60 :hit "away" :time 1.2)
                  '(:move 0 40 :hit "rb" :time 1.6) '(:up 0 40 :hit "rb" :time 2))
           :test #'equal)
    (check "xsc7 internal record of 2026-11-26 P (the rocker's shape): a press on the upper paddle is its sensor's alone; one slid from the lower paddle to the upper is a miss"
           '(((("ts-up" :up)) 0) (nil 1))
           (list (let ((r (xsc7-run '((:down 5 5 :hit "paddle-up") (:up 5 5 :hit "paddle-up" :time 1)))))
                   (list (xsc7-sent r) (count-if (lambda (x) (getf x :miss)) r)))
                 (let ((r (xsc7-run '((:down 5 15 :hit "paddle-down") (:move 5 5 :hit "paddle-up" :time 0.5)
                                      (:up 5 5 :hit "paddle-up" :time 1)))))
                   (list (xsc7-sent r) (count-if (lambda (x) (getf x :miss)) r))))
           :test #'equal)
    (check "xsc7 internal record of 2026-11-26 X: activeTime the down's time, touchCount the most touches down; a hold is touchTime less activeTime"
           '("2.5" "2" "4" 1.5d0)
           (let ((up (car (last (xsc7-run '((:down 0 40 :hit "rb" :time 2.5) (:move 0 40 :hit "rb" :time 3 :touches 2)
                                            (:up 0 40 :hit "rb" :time 4)))))))
             (list (xsc7-out up "activeTime") (xsc7-out up "touchCount") (xsc7-out up "touchTime")
                   ;; NIL, not an error, when the record lacks either
                   ;; (internal record of 2026-11-26 S3: an arm that hides every sensor)
                   (ignore-errors (- (first (xf::sensor-numbers (xsc7-out up "touchTime")))
                                     (first (xf::sensor-numbers (xsc7-out up "activeTime")))))))
           :test #'equal)))

(defun xsc7-drag-pins ()
  "(K, U, O, C) A PlaneSensor's clamping, a free axis and autoOffset
   (20.4.2); the knob's shape, a CylinderSensor in disk mode (20.4.1)."
  (flet ((outs (name records) (mapcar (lambda (r) (xsc7-out r name)) records)))
    (let ((line (xsc7-run '((:down 0 100 :hit "rl") (:move 30 -50 :hit "away" :time 1)
                            (:move 5 350 :time 2) (:up 5 350 :time 3)))))
      (check "xsc7 internal record of 2026-11-26 K: a line sensor's translation_changed keeps x at 0 and clamps y to 0..200"
             '("0 0 0" "0 0 0" "0 200 0" "0 200 0") (outs "translation_changed" line) :test #'equal)
      (check "xsc7 internal record of 2026-11-26 K: its trackPoint_changed follows the pointer past both ends, unclamped"
             '("0 100 0" "30 -50 0" "5 350 0" "5 350 0") (outs "trackPoint_changed" line) :test #'equal))
    (check "xsc7 internal record of 2026-11-26 U: minPosition above maxPosition on x leaves x free, y still clamped"
           '("0 0 0" "40 50 0" "-40 200 0")
           (outs "translation_changed" (xsc7-run '((:down 0 100 :hit "rf") (:move 40 150 :time 1) (:up -40 400 :time 2))))
           :test #'equal)
    (flet ((two-drags (hit)
             (outs "translation_changed"
                   (nthcdr 3 (xsc7-run (list (list :down 0 0 :hit hit) (list :move 0 30 :time 1) (list :up 0 30 :time 2)
                                             (list :down 0 0 :hit hit :time 3) (list :move 0 10 :time 4)))))))
      (check "xsc7 internal record of 2026-11-26 O: autoOffset TRUE, a second drag begins at the first's last translation; FALSE, at offset again"
             '(("0 30 0" "0 40 0") ("0 0 0" "0 10 0"))
             (list (two-drags "ro") (two-drags "rn"))
             :test #'equal))
    (let ((want (mapcar (lambda (d) (/ (round (* 10000 (* d (/ pi 180)))) 10000)) '(0 10 20 10 0)))
          (turn '(170 180 -170 180 170)))
      (check "xsc7 internal record of 2026-11-26 C (the knob's shape): a CylinderSensor turned through atan2's wrap and back, about \"0 0 1\", with no jump"
             (list want '("0 0 1"))
             (let ((r (xsc7-run (xsc7-turn "rk" turn))))
               (list (xsc7-angles r)
                     (remove-duplicates (mapcar (lambda (x) (subseq (xsc7-out x "rotation_changed") 0 5)) r) :test #'string=)))
             :test #'equal)
      (check "xsc7 internal record of 2026-11-26 C: minAngle 0 and maxAngle 0.1 clamp the turn; the default (0 above -1) left it free"
             (list 0 1/10 1/10 1/10 0)
             (xsc7-angles (xsc7-run (xsc7-turn "rk2" turn)))
             :test #'equal))))

(defun xsc7-producer-pins ()
  "(E) A sensor's records reach the producer as gestures to its ending, the
   outputs the event context; a record lacking an output its action reads
   is refused, as any gesture is (internal record of 2026-11-14)."
  (let* ((source (xsc1-parse (uiop:read-file-string
                              (asdf:system-relative-pathname "cl-xml-vocabularies-xforms"
                                                             "../docs/investigations/plan-0572/slider.xml"))))
         (session (xf:make-scene-session (xf:make-form-model source)
                                         :substrate (xsc1-parse (xf:scene-substrate-to-string source))))
         (player (xf:scene-session-player session)))
    (check "xsc7 internal record of 2026-11-26 E: the slider's PlaneSensor pressed at y=100 in its strip and released: two records sent, the level 50"
           '(2 "50")
           (let ((records (append (xf:scene-player-pointer player :down 60 140 :hit "level~e12")
                                  (xf:scene-player-pointer player :up 60 140 :hit "level~e12" :time 1))))
             (dolist (r records)
               (let ((ev (xf:scene-sensor-events (list r) (xf:scene-player-revision player))))
                 (when ev (xf:scene-session-send session ev))))
             (list (count-if (lambda (r) (getf r :send)) records)
                   (let ((v (xf:scene-player-query player "string(//svg:*[@s:id='level~t'])")))
                     (if (listp v) (first v) v))))
           :test #'equal)
    (check "xsc7 internal record of 2026-11-26 E: a record without trackPoint_changed is refused, naming it"
           t
           (handler-case
               (progn (xf:scene-handle-events (xf:scene-session-producer session)
                                              (format nil "<events xmlns=\"~a\" after-revision=\"~d\"><gesture ending=\"set-level\" target=\"level~~e13\"><with name=\"s:isActive\" value=\"false\"/></gesture></events>"
                                                      xf:+scene-namespace-uri+ (xf:scene-player-revision player)))
                      nil)
             (xf:scene-event-refused (c) (and (search "s:trackPoint_changed" (xf:scene-event-refused-reason c)) t))))))

(defun xsc7-golden-samples ()
  "The golden trace's session over +XSC7-SCENE+: a tie, a line drag past both
   ends, a press, a slide-off, two drags with autoOffset, the knob through
   the wrap, and a two-touch hold."
  (append '((:down 0 20 :hit "rt" :time 0) (:move 4 26 :hit "rt" :time 0.25) (:up 4 26 :hit "rt" :time 0.5)
            (:down 0 100 :hit "rl" :time 1) (:move 30 -50 :hit "away" :time 1.25) (:move 5 350 :time 1.5) (:up 5 350 :time 1.75)
            (:down 0 40 :hit "rb" :time 2) (:up 0 40 :hit "rb" :time 2.125)
            (:down 0 40 :hit "rb" :time 3) (:move 0 60 :hit "away" :time 3.25) (:up 0 60 :hit "away" :time 3.5)
            (:down 0 0 :hit "ro" :time 4) (:move 0 30 :hit "ro" :time 4.25) (:up 0 30 :hit "ro" :time 4.5)
            (:down 0 0 :hit "ro" :time 5) (:move 0 10 :hit "ro" :time 5.25) (:up 0 10 :hit "ro" :time 5.5))
          ;; the knob through the wrap (170, 180, -170, 180, 170 degrees on
          ;; a radius of 50 about (100 100)), its points written out as the
          ;; trace has them: computed by the host's cos and sin they differed
          ;; in the last place between the Apple M5 Max machine and the x86-64 Intel Mac (internal record of 2026-11-26), so a
          ;; golden session's inputs are numbers, not a host's arithmetic
          '((:down 50.7596123493896d0 108.68240888334651d0 :hit "rk" :time 6)
            (:move 50 100 :hit "rk" :time 25/4)
            (:move 50.7596123493896d0 91.31759111665349d0 :hit "rk" :time 13/2)
            (:move 50 100 :hit "rk" :time 27/4)
            (:up 50.7596123493896d0 108.68240888334651d0 :hit "rk" :time 7))
          '((:down 0 40 :hit "rb" :time 8) (:down 2 41 :hit "rb" :time 8.5 :touches 2) (:up 2 41 :hit "rb" :time 9.5))))

(defun xsc7-golden-trace ()
  "The golden trace's lines, as SCENE-SENSOR-TRACE gives them now."
  (xf:scene-sensor-trace (xf:scene-player-apply (xf:make-scene-player) (xsc7-frame)) (xsc7-golden-samples)))

(defparameter +xsc7-readings+
  '(("the plane" xf::scene-local-point function
     "is the clause's (ISO/IEC 19775-1:2023 20.4.2)" "is the engine's stated reading")
    ("the cylinder" xf::+sensor-field-defaults+ variable
     "is the engine's stated" "is the clause's own rule (20.4.1")
    ("the turn" xf::sensor-turn-delta function
     "the engine's stated reading — ISO/IEC 19775-1:2023 20.4.1")
    ("the shape" xf::sensor-over-p function
     "is the engine's stated reading — ISO/IEC 19775-1:2023 20.2.1")
    ("the touch" xf::sensor-touch-time-p function
     "is the engine's stated reading — ISO/IEC 19775-1:2023 20.4.4"))
  "internal record of 2026-11-26 (decision of 2026-11-26): internal record of 2026-11-26's F3 readings, each with the rule it
   is cited at and the words that say whether it is the clause's or the
   engine's stated reading. Clause 20 is not tracked (its page states no
   copying terms), so the citations are by clause number and nothing is
   quoted.")

(defun xsc7-reading-pins ()
  "(Q) Each F3 reading cited at its rule, as the clause's or the engine's
   (decision of 2026-11-26)."
  (loop for (name symbol kind . phrases) in +xsc7-readings+
        do (check (format nil "xsc7 internal record of 2026-11-26 Q (decision of 2026-11-26): ~a, cited at ~(~a~) as the clause's or the engine's reading" name symbol)
                  t
                  (let ((doc (and (documentation symbol kind)
                                  (cl-ppcre:regex-replace-all "\\s+" (documentation symbol kind) " "))))
                    (and doc (search "Decision of 2026-11-26" doc) (every (lambda (p) (search p doc)) phrases) t)))))

(defun test-xquery-reader-xsc7-scene-sensors ()
  "XSC7 (internal record of 2026-11-26): X3D's pointing-device sensors in the scene grammar and
   the headless player."
  (format t "~%--- XSC7: X3D's pointing-device sensors (internal record of 2026-11-26) ---~%")
  (xsc7-vocabulary-pins)
  (xsc7-activation-pins)
  (xsc7-touch-pins)
  (xsc7-drag-pins)
  (xsc7-producer-pins)
  (xsc7-reading-pins)
  (check "xsc7 internal record of 2026-11-26 R: the golden trace (internal record of 2026-11-26/golden-sensor-trace.txt) reproduced line for line"
         (xsc6-lines "plan-0572/golden-sensor-trace.txt")
         (xsc7-golden-trace)
         :test #'equal))
