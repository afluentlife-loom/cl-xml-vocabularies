;;;; xforms/test/xsc6-scene-player.lisp — XSC6 (internal record of 2026-11-15 H7, 2026-11-15): the
;;;; HEADLESS scene player (scene-player.lisp). It folds every golden set to
;;;; the trees XSC1's independent player and the Swift player hold, refuses a
;;;; gap or a bad op whole, answers XPath over its tree, and joined to a
;;;; producer in a session it shows what a device shows. A planted
;;;; falsification per family.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xsc6-lines (name)
  "The lines of internal record of 2026-11-14's or internal record of 2026-11-15's file NAME (\"internal record of 2026-11-15/golden-folds.txt\")."
  (remove "" (uiop:split-string
              (uiop:read-file-string
               (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" (format nil "../docs/investigations/~a" name))
               :external-format :utf-8)
              :separator '(#\Newline))
          :test #'string=))

(defun xsc6-folds (frames &key (skip -1))
  "Each frame of FRAMES applied in turn to one player, the fold after each;
   frame SKIP (planted) is applied with its ops taken out."
  (let ((p (xf:make-scene-player)))
    (loop for f in frames for i from 0
          do (xf:scene-player-apply p (if (= i skip) (cl-ppcre:regex-replace "(?s)^(<frame[^>]*>).*(</frame>)$" f "\\1\\2") f))
          collect (xf:scene-player-svg p))))

(defun xsc6-agree (frames folds)
  (count t (mapcar #'string= (xsc6-folds frames) folds)))

(defun xsc6-looks-text (player)
  "PLAYER's looks in s2-golden-looks.lisp's form, one line per item."
  (let ((looks (xf:scene-player-looks player)))
    (format nil "~{~a~^~%~}"
            (mapcar (lambda (item)
                      (format nil "~a~c~{~a~^;~}" (first item) #\Tab
                              (mapcar (lambda (a) (format nil "~a=~a" (car a) (cdr a))) (gethash (first item) looks))))
                    (xf:scene-player-items player)))))

(defun xsc6-refused (player frame)
  "(REFUSED-P GAP-P) for FRAME on PLAYER."
  (handler-case (progn (xf:scene-player-apply player frame) (list nil nil))
    (xf:scene-frame-refused (c) (list t (xf:scene-frame-refused-gap-p c)))))

(defparameter +xsc6-h+
  "<frame xmlns=\"http://afluentlife.com/ns/ui-scene\" xmlns:s=\"http://afluentlife.com/ns/ui-scene\" xmlns:svg=\"http://www.w3.org/2000/svg\"")

(defun xsc6-node-graph-session ()
  (let ((source (xsc1-parse (xsc2-source))))
    (xf:make-scene-session (xf:make-form-model source)
                           :substrate (xsc1-parse (xf:scene-substrate-to-string source)))))

(defun xsc6-strip-labels (text)
  "TEXT without its s:label: the attributes, and the sets of it."
  (cl-ppcre:regex-replace-all "<set id=\"[^\"]*\" name=\"s:label\"[^>]*/>"
                              (cl-ppcre:regex-replace-all " s:label=\"[^\"]*\"" text "") ""))

(defun xsc6-label-pins ()
  "H8 (internal record of 2026-11-15; David, 2026-11-15: \"Yes, add s:label\")."
  (let* ((golden (uiop:read-file-string (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "../docs/investigations/plan-0250/golden-frames.txt")
                                        :external-format :utf-8))
         (sha (lambda (s) (string-downcase (ironclad:byte-array-to-hex-string
                                            (ironclad:digest-sequence :sha256 (babel:string-to-octets s :encoding :utf-8)))))))
    (check "xsc6 H8: the golden frames with s:label taken out are internal record of 2026-11-14's, byte for byte (dc9d533a…b304)"
           "dc9d533a827ab5148853f4e6d70b013fca378294d8d73871ea02207e9263b304"
           (funcall sha (xsc6-strip-labels golden)))
    (check "xsc6 H8 (planted): the golden frames as they are now are not internal record of 2026-11-14's"
           nil (string= (funcall sha golden) "dc9d533a827ab5148853f4e6d70b013fca378294d8d73871ea02207e9263b304")))
  (let* ((fm (xf:make-form-model (xsc1-parse (uiop:read-file-string (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "data/address.xhtml")))))
         (s (xf:make-scene-session fm))
         (label (lambda (key) (getf (find key (xf:scene-player-keyed (xf:scene-session-player s))
                                          :key (lambda (k) (getf k :key)) :test #'equal)
                                    :label))))
    (check "xsc6 H8: a control's item names it by its label: an input's (nameAU, Name), a trigger's (backAU, whose label is Country), a select1's (country)"
           '("Name" "Country" "Country")
           (mapcar label '("nameAU" "backAU" "country"))
           :test #'equal)
    (check "xsc6 H8: a switch and a case carry no label (none in the IR)"
           '(nil nil) (mapcar label '("steps" "address-AU")) :test #'equal)
    (let ((before (funcall label "continue")))
      (xf:scene-session-act s :set-value "country" "AU")
      (check "xsc6 H8: a computed label follows its data: choosing AU is an s:label set on continue in the next frame"
             (list "Next: " "Next: Australian address" t)
             (list before (funcall label "continue")
                   (and (search "<set id=\"continue\" name=\"s:label\" value=\"Next: Australian address\"/>"
                                (car (last (xf:scene-session-frames s))))
                        t))
             :test #'equal))))

(defun xsc6-slice-pins ()
  "internal record of 2026-11-15 (David, 2026-11-15: \"Yes, both steps\"): s:live reaches a
   frame, and a live drag's dependency slice is derived from the form alone."
  (let* ((inv (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "../docs/investigations/"))
         (producer (lambda (rel)
                     (let ((source (xsc1-parse (uiop:read-file-string (merge-pathnames rel inv)))))
                       (xf:make-scene-producer (xf:make-form-model source)
                                               :substrate (xsc1-parse (xf:scene-substrate-to-string source))))))
         (live (funcall producer "plan-0261/node-graph-live.xml"))
         (plain (funcall producer "plan-0235/node-graph-scene.xml"))
         (live-frame (xf:scene-first-frame live))
         (plain-frame (xf:scene-first-frame plain)))
    (check "xsc6 internal record of 2026-11-15 S1: s:live reaches each node item of the live form's first frame, and only there"
           '(2 nil t)
           (list (cl-ppcre:count-matches "s:live=\"drag\"" live-frame)
                 (and (search "s:live" plain-frame) t)
                 (string= plain-frame (cl-ppcre:regex-replace-all " s:live=\"drag\"" live-frame "")))
           :test #'equal)
    (check "xsc6 internal record of 2026-11-15 S1: the live frame is valid against scene-delta.rnc; planted, an s:live naming no gesture it allows is not"
           '(t nil)
           (list (and (xsc1-valid-p live-frame) t)
                 (and (xsc1-valid-p (cl-ppcre:regex-replace "s:live=\"drag\"" live-frame "s:live=\"tap\"")) t))
           :test #'equal)
    (let* ((slice (xsc1-parse (xf:scene-drag-slice live)))
           (q (lambda (path) (xc-xpath-strings (format nil "(~a) ! string(.)" path) slice))))
      (check "xsc6 internal record of 2026-11-15 H3: the live form's slice ships the layout and graph instances, both nodes' writes, six reads (each node's transform, the edge's four endpoints), nothing refused"
             '(("graph" "layout") ("nodes~i2~e1" "nodes~i3~e1") 6 0)
             (list (funcall q "/*/*[local-name()='instance']/@id")
                   (sort (funcall q "/*/*[local-name()='write']/@item") #'string<)
                   (length (funcall q "/*/*[local-name()='read']"))
                   (length (funcall q "/*/*[local-name()='refused']")))
             :test #'equal)
      (check "xsc6 internal record of 2026-11-15 H3: an edge end's expression, its instance() a variable, read with its dep as context"
             '("$instance-layout/pos[@of = current()/../@name]/@x + 120" "graph" "*[1]/*[1]")
             (append (funcall q "/*/*[local-name()='read'][@name='x1']/*")
                     (funcall q "/*/*[local-name()='read'][@name='x1']/@context-instance")
                     (funcall q "/*/*[local-name()='read'][@name='x1']/@context"))
             :test #'equal)
      (check "xsc6 internal record of 2026-11-15 H3: a write's setvalue, event() a variable"
             '("$instance-layout/pos[@of = $event-item/@name]/@x" "$event-x")
             (append (funcall q "(/*/*[local-name()='write'])[1]/*[1]/@ref")
                     (funcall q "(/*/*[local-name()='write'])[1]/*[1]/@value"))
             :test #'equal))
    (check "xsc6 internal record of 2026-11-15 H3 (planted): any other XForms function refuses; a plain XPath call does not"
           '("index" nil)
           (list (nth-value 2 (xf::slice-rewrite "instance('a')/x[index('r')]"))
                 (nth-value 2 (xf::slice-rewrite "count(instance('a')/x) + string-length('index')")))
           :test #'equal)))

(defun xsc6-slider-pins ()
  "internal record of 2026-11-16 S1 (David, 2026-11-16: bespoke controls): the vertical labelled
   slider, an xf:range with an SVG face. Its group carries the range's
   semantics (H2), its hit strip a live PlaneSensor line sensor (internal record of 2026-11-26:
   s:track retired), and the sensor's slice is derived from the form alone;
   XForms's min, max and avg refuse."
  (let* ((form (lambda (plan)
                 (xsc1-parse (uiop:read-file-string
                              (asdf:system-relative-pathname "cl-xml-vocabularies-xforms"
                                                             (format nil "../docs/investigations/~a/slider.xml" plan))))))
         (make (lambda (source) (xf:make-scene-producer (xf:make-form-model source)
                                                        :substrate (xsc1-parse (xf:scene-substrate-to-string source)))))
         (p (funcall make (funcall form "plan-0572")))
         (frame (xf:scene-first-frame p)))
    (check "xsc6 internal record of 2026-11-16 H2: the range's group carries its label and s:range \"0 100 5\"; the strip a live line sensor (internal record of 2026-11-26) and, DEPRECATED, the live s:track it is read as (internal record of 2026-11-26)"
           '(1 1 1 1)
           (list (cl-ppcre:count-matches "s:key=\"level\" s:label=\"Level\" s:range=\"0 100 5\"" frame)
                 (cl-ppcre:count-matches "<insert parent=\"level~e12\"><s:PlaneSensor s:ending=\"set-level\" s:id=\"level~e13\" s:live=\"true\" s:maxPosition=\"0 200\" s:minPosition=\"0 0\"/></insert>" frame)
                 (cl-ppcre:count-matches "s:range=" frame)
                 (cl-ppcre:count-matches "s:id=\"level~e12\" s:live=\"track\" s:track=\"set-level\"" frame))
           :test #'equal)
    (check "xsc6 internal record of 2026-11-16 (internal record of 2026-11-26 H3): a control with its own face emits its value text hidden, kept for a screen reader"
           1 (cl-ppcre:count-matches "<svg:text s:id=\"level~t\" visibility=\"hidden\">40</svg:text>" frame))
    ;; internal record of 2026-11-26: the plant is a fault neither s:range nor the gesture's
    ;; spelling carries (s:track or a sensor), so dropping either reddens
    ;; only the pins that read it; a plant that misses leaves the frame
    ;; valid, and the pin red
    (check "xsc6 internal record of 2026-11-16: the slider's frame is valid against scene-delta.rnc; planted, an s:edit naming no field kind on the range's group is not"
           '(t nil)
           (list (and (xsc1-valid-p frame) t)
                 (and (xsc1-valid-p (cl-ppcre:regex-replace "s:key=\"level\"" frame "s:key=\"level\" s:edit=\"range\"")) t))
           :test #'equal)
    (let* ((slice (xsc1-parse (xf:scene-drag-slice p)))
           (q (lambda (path) (xc-xpath-strings (format nil "(~a) ! string(.)" path) slice))))
      (check "xsc6 internal record of 2026-11-16 H1 (internal record of 2026-11-26, internal record of 2026-11-26): the sensor's slice: its write and, DEPRECATED, the strip's (the s:track alias), with no repeat item, the sensor's reading $event-trackPoint_changed, the strip's $event-y; the thumb's cy and the fill's y and height, nothing refused"
             '(("level~e12" "level~e13") ("" "") (0 1) (1 0) ("level~e11:cy" "level~e4:height" "level~e4:y") 0)
             (list (funcall q "/*/*[local-name()='write']/@item")
                   (funcall q "/*/*[local-name()='write']/@item-instance")
                   (mapcar (lambda (v) (cl-ppcre:count-matches "\\$event-trackPoint_changed" v))
                           (funcall q "/*/*[local-name()='write']/*[1]/@value"))
                   (mapcar (lambda (v) (cl-ppcre:count-matches "\\$event-y\\b" v))
                           (funcall q "/*/*[local-name()='write']/*[1]/@value"))
                   (sort (funcall q "/*/*[local-name()='read']/concat(@item, ':', @name)") #'string<)
                   (length (funcall q "/*/*[local-name()='refused']")))
             :test #'equal))
    (check "xsc6 internal record of 2026-11-16 H1 (internal record of 2026-11-26): the producer answers the sensor's record at y=100 with level 50, the thumb and fill moved"
           '(t t)
           (let ((f (xf:scene-handle-events p "<events xmlns=\"http://afluentlife.com/ns/ui-scene\" after-revision=\"0\"><gesture ending=\"set-level\" target=\"level~e13\"><with name=\"s:isActive\" value=\"true\"/><with name=\"s:trackPoint_changed\" value=\"0 100 0\"/></gesture></events>")))
             (list (and (search "<content id=\"level~t\">50</content>" f) t)
                   (and (search "<set id=\"level~e11\" name=\"cy\" value=\"100\"/>" f) t)))
           :test #'equal)
    (let* ((old (funcall make (funcall form "plan-0262")))
           (twin (funcall make (xsc6-investigation-source "plan-0583/slider-twin.xml")))
           (old-frame (xf:scene-first-frame old)))
      (check "xsc6 internal record of 2026-11-26 (decision of 2026-11-26, replacing internal record of 2026-11-26's retirement pin): s:track is an alias — internal record of 2026-11-16's slider and its sensor twin give byte-equal first frames, valid, holding the strip's live s:track and the PlaneSensor it is read as, and byte-equal slices"
             '(t t 1 1 t)
             (list (string= old-frame (xf:scene-first-frame twin))
                   (and (xsc1-valid-p old-frame) t)
                   (cl-ppcre:count-matches "s:id=\"level~e12\" s:live=\"track\" s:track=\"set-level\"" old-frame)
                   (cl-ppcre:count-matches "<insert parent=\"level~e12\"><s:PlaneSensor s:ending=\"set-level\" s:id=\"level~e13\" s:live=\"true\"/></insert>" old-frame)
                   (string= (xf:scene-drag-slice old) (xf:scene-drag-slice twin)))
             :test #'equal))
    (check "xsc6 internal record of 2026-11-16 (planted): XForms's min, max and avg refuse (they shadow XPath's: min((100, 50)) is NaN to XForms 1.1)"
           '("min" "max" "avg" nil)
           (list (nth-value 2 (xf::slice-rewrite "min((100, $v))"))
                 (nth-value 2 (xf::slice-rewrite "max((0, 1))"))
                 (nth-value 2 (xf::slice-rewrite "avg(instance('a')/x)"))
                 (nth-value 2 (xf::slice-rewrite "let $min := 1 return $min + string-length('max')")))
           :test #'equal)))

(defun xsc6-investigation-source (rel)
  "The form at internal record docs/investigations/REL, parsed."
  (xsc1-parse (uiop:read-file-string
               (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" (format nil "../docs/investigations/~a" rel)))))

(defun xsc6-slider-answers (rel mode)
  "The slider at internal record docs/investigations/REL answered at each of
   internal record of 2026-11-16/slider-answers.tsv's heights, one session: (Y CY FILL-Y
   FILL-HEIGHT LEVEL) each, or (Y :REFUSED), or (Y :NONE) when nothing is
   sent. MODE :PLAYER — a press and release on the strip through the
   headless player's sensors; :TRACK — the gesture a player reading s:track
   sends (selvedge's ScenePlayer): s:x and s:y to set-level on the strip."
  (let* ((source (xsc6-investigation-source rel))
         (session (xf:make-scene-session (xf:make-form-model source)
                                         :substrate (xsc1-parse (xf:scene-substrate-to-string source))))
         (player (xf:scene-session-player session)))
    (flet ((q (path) (let ((v (xf:scene-player-query player path))) (if (listp v) (or (first v) "") v))))
      (loop for row in (rest (xsc6-lines "plan-0262/slider-answers.tsv"))
            for y = (first (uiop:split-string row :separator '(#\Tab)))
            collect (handler-case
                        (let ((sent 0))
                          (ecase mode
                            (:player
                             (dolist (r (append (xf:scene-player-pointer player :down 60 (+ 40 (parse-integer y)) :hit "level~e12")
                                                (xf:scene-player-pointer player :up 60 (+ 40 (parse-integer y)) :hit "level~e12" :time 1)))
                               (let ((ev (xf:scene-sensor-events (list r) (xf:scene-player-revision player))))
                                 (when ev (incf sent) (xf:scene-session-send session ev)))))
                            (:track
                             (incf sent)
                             (xf:scene-session-send
                              session
                              (format nil "<events xmlns=\"~a\" after-revision=\"~d\"><gesture ending=\"set-level\" target=\"level~~e12\"><with name=\"s:x\" value=\"0\"/><with name=\"s:y\" value=\"~a\"/></gesture></events>"
                                      xf:+scene-namespace-uri+ (xf:scene-player-revision player) y))))
                          (if (zerop sent)
                              (list y :none)
                              (format nil "~a~c~a~c~a~c~a~c~a" y #\Tab
                                      (q "string(//svg:*[@s:id='level~e11']/@cy)") #\Tab
                                      (q "string(//svg:*[@s:id='level~e4']/@y)") #\Tab
                                      (q "string(//svg:*[@s:id='level~e4']/@height)") #\Tab
                                      (q "string(//svg:*[@s:id='level~t'])"))))
                      (xf:scene-event-refused () (list y :refused)))))))

(defun xsc6-track-alias-pins ()
  "internal record of 2026-11-26 (decision of 2026-11-26): s:track kept one release as an alias of the
   PlaneSensor, DEPRECATED. A scene written with s:track (internal record of 2026-11-16's
   slider) and its sensor twin answer the same 39 heights through the
   headless player's PlaneSensor; a player that reads s:track (selvedge's
   ScenePlayer, not on this host) still drives the migrated slider
   (internal record of 2026-11-26's) — the frame carries s:track, the producer answers its
   gesture, the slice holds the strip's write; the grammar marks s:track
   deprecated."
  (let ((want (rest (xsc6-lines "plan-0262/slider-answers.tsv"))))
    (check "xsc6 internal record of 2026-11-26 (decision of 2026-11-26): internal record of 2026-11-16's s:track slider and its sensor twin, pressed and released at the 39 heights through the headless player, each answer as slider-answers.tsv"
           (list want want)
           (list (xsc6-slider-answers "plan-0262/slider.xml" :player)
                 (xsc6-slider-answers "plan-0583/slider-twin.xml" :player))
           :test #'equal)
    (check "xsc6 internal record of 2026-11-26 (decision of 2026-11-26): the migrated slider (internal record of 2026-11-26) answers the s:track player's gesture, s:x and s:y to the strip, at the 39 heights as slider-answers.tsv"
           want (xsc6-slider-answers "plan-0572/slider.xml" :track) :test #'equal)
    (let* ((source (xsc6-investigation-source "plan-0572/slider.xml"))
           (p (xf:make-scene-producer (xf:make-form-model source)
                                      :substrate (xsc1-parse (xf:scene-substrate-to-string source))))
           (frame (xf:scene-first-frame p))
           (slice (xf:scene-drag-slice p))
           (value (first (xc-xpath-strings "string((/*/*[local-name()='write'][@item='level~e12']/*[1]/@value)[1])"
                                           (xsc1-parse slice)))))
      (check "xsc6 internal record of 2026-11-26 (decision of 2026-11-26): the migrated slider's slice, the strip's write evaluated by plain XPath 3.1 with $event-x and $event-y bound (the s:track player's binding), gives the 39 levels"
             (mapcar (lambda (row) (fifth (uiop:split-string row :separator '(#\Tab)))) want)
             (mapcar (lambda (row)
                       (handler-case
                           (let ((v (xeval:evaluate-xpath (format nil "string(~a)" value)
                                                          :environment (xeval:make-environment
                                                                        :variables (list (cons "event-x" "0")
                                                                                         (cons "event-y" (first (uiop:split-string row :separator '(#\Tab)))))))))
                             (if (listp v) (first v) v))
                         (error () :error)))
                     want)
             :test #'equal)
      (check "xsc6 internal record of 2026-11-26: the migrated slider's frame and slice are internal record of 2026-11-26's artefacts, byte for byte, and differ from internal record of 2026-11-26's only by the strip's s:track and the strip's write"
             '(t t t t)
             (list (string= frame (uiop:read-file-string (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "../docs/investigations/plan-0583/slider-frame0.xml")))
                   (string= slice (uiop:read-file-string (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "../docs/investigations/plan-0583/slider-slice.xml")))
                   (string= (cl-ppcre:regex-replace " s:live=\"track\" s:track=\"set-level\"" frame "")
                            (uiop:read-file-string (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "../docs/investigations/plan-0572/slider-frame0.xml")))
                   (string= (cl-ppcre:regex-replace "<write item=\"level~e12\".*?</write>" slice "")
                            (uiop:read-file-string (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "../docs/investigations/plan-0572/slider-slice.xml"))))
             :test #'equal))
    (let ((rnc (uiop:read-file-string (xf:scene-delta-grammar-path))))
      (flet ((doc-before (pattern)
               ;; the ## lines directly above the line PATTERN matches
               (let* ((lines (uiop:split-string rnc :separator '(#\Newline)))
                      (at (position-if (lambda (l) (cl-ppcre:scan pattern l)) lines)))
                 (and at (format nil "~{~a~^ ~}"
                                 (reverse (loop for i downfrom (1- at) to 0
                                                for l = (string-trim " " (nth i lines))
                                                while (and (>= (length l) 2) (string= "##" l :end2 2))
                                                collect (string-trim " " (subseq l 2)))))))))
        (check "xsc6 internal record of 2026-11-26 (decision of 2026-11-26): the grammar marks s:track, and \"track\" in s:live, DEPRECATED, naming decision of 2026-11-26 and the release it goes in"
               '(t t t t)
               (let ((track (doc-before "^\\s*attribute s:track \\{"))
                     (live (doc-before "^\\s*attribute s:live \\{")))
                 (list (and track (search "DEPRECATED (decision of 2026-11-26)" track) t)
                       (and track (search "it goes in the next main integration after the one that lands internal record of 2026-11-26 and internal record of 2026-11-26" track) t)
                       (and live (search "\"track\": DEPRECATED (decision of 2026-11-26)" live) t)
                       (and live (search "going with it in the same release" live) t)))
               :test #'equal)))))

(defun test-xquery-reader-xsc6-scene-player ()
  "XSC6 (internal record of 2026-11-15 H7): the headless scene player."
  (format t "~%--- XSC6: the headless scene player (internal record of 2026-11-15 H7) ---~%")
  (xsc6-label-pins)
  (xsc6-slice-pins)
  (xsc6-slider-pins)
  (xsc6-track-alias-pins)
  ;; the folds: three players, one tree
  (check "xsc6 H7: the 22 golden frames fold to XSC1's trees, byte for byte"
         22 (xsc6-agree (xsc6-lines "plan-0250/golden-frames.txt") (xsc6-lines "plan-0254/golden-folds.txt")))
  (check "xsc6 H7: the order set (before, move) folds to XSC1's trees"
         10 (xsc6-agree (xsc6-lines "plan-0254/golden-order-frames.txt") (xsc6-lines "plan-0254/golden-order-folds.txt")))
  (check "xsc6 H7 (planted): skipping one frame's ops is seen"
         nil (equal (xsc6-folds (xsc6-lines "plan-0250/golden-frames.txt") :skip 1)
                    (xsc6-lines "plan-0254/golden-folds.txt")))
  (let* ((frames (xsc6-lines "plan-0254/golden-style-frames.txt"))
         (want (remove "" (cl-ppcre:split "(?m)^frame [0-9]+\\n" (uiop:read-file-string
                                                                  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "../docs/investigations/plan-0254/golden-style-looks.txt")
                                                                  :external-format :utf-8))
                       :test #'string=))
         (p (xf:make-scene-player)))
    (check "xsc6 H7: after each styled frame, every item's look is the golden look (Swift's too)"
           (length frames)
           (loop for f in frames for w in want
                 do (xf:scene-player-apply p f)
                 count (string= (xsc6-looks-text p) (string-right-trim '(#\Newline) w)))))
  ;; all or nothing
  (let* ((frames (xsc6-lines "plan-0250/golden-frames.txt"))
         (p (xf:make-scene-player)))
    (xf:scene-player-apply p (first frames))
    (let ((before (xf:scene-player-svg p)))
      (check "xsc6 H7: a frame after a missed one is refused as a gap, and nothing of it is applied"
             (list '(t t) before 0)
             (list (xsc6-refused p (third frames)) (xf:scene-player-svg p) (xf:scene-player-revision p))
             :test #'equal)
      (check "xsc6 H7: a frame whose second op names no item is refused, not a gap, and its first op is not applied"
             (list '(t nil) before)
             (list (xsc6-refused p (format nil "~a revision=\"1\"><set id=\"scene\" name=\"class\" value=\"planted\"/><set id=\"no-such-item\" name=\"x\" value=\"1\"/></frame>" +xsc6-h+))
                   (xf:scene-player-svg p))
             :test #'equal)
      (check "xsc6 H7: text that is not a frame is refused"
             '(t nil) (xsc6-refused p "<events xmlns=\"http://afluentlife.com/ns/ui-scene\" after-revision=\"0\"/>")
             :test #'equal)
      (xf:scene-player-apply p (seventh frames))
      (check "xsc6 H7: a full frame recovers from anything" (seventh (xsc6-lines "plan-0254/golden-folds.txt"))
             (xf:scene-player-svg p))))
  (check "xsc6 H7: nested inserts fold as the same inserts flat"
         (xsc6-folds (list (format nil "~a full=\"true\" revision=\"0\"><insert><svg:svg s:id=\"scene\"/></insert><insert parent=\"scene\"><svg:g s:id=\"g\"/></insert><insert parent=\"g\"><svg:rect s:id=\"r\" width=\"1\"/></insert><insert parent=\"g\"><svg:text s:id=\"t\">x</svg:text></insert></frame>" +xsc6-h+)))
         (xsc6-folds (list (format nil "~a full=\"true\" revision=\"0\"><insert><svg:svg s:id=\"scene\"><svg:g s:id=\"g\"><svg:rect s:id=\"r\" width=\"1\"/><svg:text s:id=\"t\">x</svg:text></svg:g></svg:svg></insert></frame>" +xsc6-h+)))
         :test #'equal)
  ;; a headless user's view, and a session
  (let ((s (xsc6-node-graph-session)))
    (let ((p (xf:scene-session-player s)))
      (check "xsc6 H7: XPath over the tree reads node b's label and a's position"
             '("b" "translate(40 40)")
             (list (xf:scene-player-query p "string(//svg:*[@s:key = 'nodes@2']//svg:text[1])")
                   (xf:scene-player-query p "string(//svg:*[@s:key = 'nodes@1']/svg:g/@transform)"))
             :test #'equal)
      (check "xsc6 H7: the keyed items are what a user can act on: both nodes and the edge, with their keys"
             '("edges@1" "nodes@1" "nodes@2")
             (sort (remove-if-not (lambda (k) (cl-ppcre:scan "@" k)) (mapcar (lambda (k) (getf k :key)) (xf:scene-player-keyed p)))
                   #'string<)
             :test #'equal))
    (dolist (e +xsc4-session+) (xf:scene-session-send s e))
    (check "xsc6 H7: XSC4's gestures through a session give XSC4's frames, byte for byte"
           (xsc4-run +xsc4-session+) (xf:scene-session-frames s) :test #'equal)
    (check "xsc6 H7: the session's tree is a fresh full frame's (fold(frames) = full)"
           (let ((fresh (xf:make-scene-player)))
             (xf:scene-player-apply fresh (xf:scene-first-frame (xf:make-scene-producer (xf::scene-producer-fm (xf:scene-session-producer s))
                                                                                          :substrate (xf::scene-producer-substrate (xf:scene-session-producer s)))))
             (xf:scene-player-svg fresh))
           (xf:scene-player-svg (xf:scene-session-player s)))
    (check "xsc6 H7: the tap left a selected; its look, read headless, has the selected stroke"
           '("#3182ce" "3")
           (let ((look (gethash "nodes~i2~e2" (xf:scene-player-looks (xf:scene-session-player s)))))
             (list (cdr (assoc "stroke" look :test #'string=)) (cdr (assoc "stroke-width" look :test #'string=))))
           :test #'equal))
  ;; the address form, acted on by key through a session
  (let* ((fm (xf:make-form-model (xsc1-parse (uiop:read-file-string (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "data/address.xhtml")))))
         (s (xf:make-scene-session fm))
         (p (xf:scene-session-player s)))
    (check "xsc6 H7: nameAU is keyed on the address form, with no text yet"
           '("nameAU" "") (let ((k (find "nameAU" (xf:scene-player-keyed p) :key (lambda (k) (getf k :key)) :test #'equal)))
                            (list (getf k :key) (getf k :text)))
           :test #'equal)
    (xf:scene-session-act s :set-value "nameAU" "Ada Lovelace")
    (check "xsc6 H7: a set-value by key through a session reaches the model, and the next frame shows it in every control bound to the name"
           '("Ada Lovelace" "Ada Lovelace" "Ada Lovelace" 1)
           (list (xf:form-model-string fm "string((//*[local-name() = 'name'])[1])")
                 (xf:scene-player-query p "string(//svg:*[@s:id = 'nameAU~t'])")
                 (xf:scene-player-query p "string(//svg:*[@s:id = 'nameJP~t'])")
                 (xf:scene-player-revision p))
           :test #'equal))
  (let* ((s (xsc6-node-graph-session))
         (before (progn (dolist (e +xsc4-session+) (xf:scene-session-send s e))
                        (xf:scene-player-svg (xf:scene-session-player s)))))
    (xf:scene-session-resync s)
    (check "xsc6 H7: a resync applies a full frame at the current revision: the tree is the one held before it, the numbering goes on"
           (list before 3 4)
           (list (xf:scene-player-svg (xf:scene-session-player s)) (xf:scene-player-revision (xf:scene-session-player s))
                 (progn (xf:scene-session-act s :set-index "nodes" 2)
                        (xf:scene-player-revision (xf:scene-session-player s))))
           :test #'equal)
    (check "xsc6 H3: a full frame at the current revision is valid, full, and numbered as the last frame"
           '(t t "4")
           (let ((f (xf:scene-full-frame (xf:scene-session-producer s))))
             (list (xsc1-valid-p f) (and (search "full=\"true\"" f) t)
                   (cl-ppcre:scan-to-strings "(?<=revision=\")[0-9]+" f)))
           :test #'equal)))
