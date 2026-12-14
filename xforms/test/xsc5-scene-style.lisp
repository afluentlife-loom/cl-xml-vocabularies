;;;; xforms/test/xsc5-scene-style.lisp — XSC5 (internal record of 2026-11-15 H2, 2026-11-15):
;;;; presentation by class through one contract addition, an SVG style
;;;; element in the scene's CSS subset (scene-style.lisp). The node graph's
;;;; classes take their look from its style element; a frame that sets a
;;;; class changes the look with no other op; a substrate override restyles
;;;; with no recompile. A planted falsification per family.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xsc5-look (scene id &rest properties)
  "ID's resolved PROPERTIES in SCENE (a producer's scene), in order."
  (let ((look (gethash id (xf:scene-resolved-styles scene))))
    (mapcar (lambda (p) (cdr (assoc p look :test #'string=))) properties)))

(defun xsc5-refused-p (sheet)
  (handler-case (progn (xf:parse-scene-style sheet) nil)
    (xf:scene-style-refused () t)))

(defparameter +xsc5-outside+
  '(".a b { fill: red }" "g > .a { fill: red }" "#x { fill: red }" "* { fill: red }"
    ".a:hover { fill: red }" "[class] { fill: red }" ".a { color: red }"
    ".a { fill: rgb(1,2,3) }" ".a { fill: red !important }" "@media print { }"
    ".a { fill: red " "/* open" ".a, { fill: red }" ".a { fill: red } junk"
    ".a { stroke-width: wide }" ".a { fill }"
    ;; refused by the !important rule alone: a text value would pass
    ".a { font-family: Helvetica !important }"
    ;; decision of 2026-11-15: url() in each letter case, one cell each, refused by name
    ".a { fill: url(#g) }" ".a { fill: URL(#g) }" ".a { fill: Url(#g) }" ".a { fill: uRl(#g) }"
    ".a { font-family: url(x) }")
  "Sheets outside the subset, one reason each.")

(defun xsc5-restyled-root (default-substrate new-sheet)
  "DEFAULT-SUBSTRATE's root fragment with its style element's text NEW-SHEET:
   an integrator's override of the look and nothing else."
  (let ((root (cl-ppcre:scan-to-strings "(?s)<fragment>.*?</fragment>" default-substrate)))
    (cl-ppcre:regex-replace "(?s)(<(?:svg:)?style[^>]*>).*?(</(?:svg:)?style>)" root
                            (list 0 new-sheet 1))))

(defparameter +xsc5-sheet-b+
  ".node { fill: #fefcbf; stroke: #975a16; stroke-width: 1.5 }
   .node.selected { stroke: #c05621; stroke-width: 3 }
   .edge { stroke: #975a16; stroke-width: 2 }
   .port { fill: #a0aec0; stroke: none } .port.out { fill: #48bb78 }
   text { font-family: Helvetica; font-size: 13; fill: #1a202c }
   .badge { font-size: 10; fill: #c53030; text-anchor: end }"
  "An integrator's look: paper-yellow nodes and brown edges.")

(defun test-xquery-reader-xsc5-scene-style ()
  "XSC5 (internal record of 2026-11-15 H2): the style element, its subset, and restyling."
  (format t "~%--- XSC5: the scene's style element (internal record of 2026-11-15 H2) ---~%")
  ;; the subset: what it refuses and how it cascades
  (check "xsc5 subset: every sheet outside the subset is refused by scene-style-refused"
         (length +xsc5-outside+) (count-if #'xsc5-refused-p +xsc5-outside+))
  (check "xsc5 decision of 2026-11-15: url() in every letter case gets the same named refusal (one cell per case form), never a colour misreading"
         '("fill: url() is outside the subset" "fill: url() is outside the subset"
           "fill: url() is outside the subset" "fill: url() is outside the subset"
           "font-family: url() is outside the subset")
         (mapcar (lambda (sheet)
                   (handler-case (progn (xf:parse-scene-style sheet) :accepted)
                     (xf:scene-style-refused (c) (xf:scene-style-refused-reason c))))
                 '(".a { fill: url(#g) }" ".a { fill: URL(#g) }" ".a { fill: Url(#g) }"
                   ".a { fill: uRl(#g) }" ".a { font-family: url(x) }"))
         :test #'equal)
  (check "xsc5 subset (planted): the node graph's own sheet, comments and px are accepted"
         nil (xsc5-refused-p ".a.b, rect { fill: #fff; stroke-width: 1.5px } /* c */ g{opacity:.5}"))
  (let ((sheet (concatenate 'string ".port.out { fill: #48bb78 } .port { fill: #a0aec0 }"
                            " text { fill: red } .badge { fill: blue } .badge { fill: navy }")))
    (flet ((look (name class &optional attrs parent-fill)
             (let ((items (list (list "p" nil "g" (if parent-fill (list (cons "fill" parent-fill)) '()) nil)
                                (list "s" "p" "style" '() sheet)
                                (list "x" "p" name (append (list (cons "class" class)) attrs) nil))))
               (cdr (assoc "fill" (gethash "x" (xf:scene-resolved-styles items)) :test #'string=)))))
      (check "xsc5 cascade: more classes beat fewer, whatever the order; a class beats a type; the later wins a tie"
             '("#48bb78" "#a0aec0" "navy" "red")
             (list (look "circle" "port out") (look "circle" "port") (look "text" "badge") (look "text" "label"))
             :test #'equal)
      (check "xsc5 cascade: a sheet beats a presentation attribute, which beats inheritance; inheritance beats the initial value"
             '("#a0aec0" "lime" "teal" "black")
             (list (look "circle" "port" '(("fill" . "lime"))) (look "rect" "plain" '(("fill" . "lime")) "teal")
                   (look "rect" "plain" '() "teal") (look "rect" "plain"))
             :test #'equal)))
  ;; prediction 1: the node graph's classes take their look from its style element
  (multiple-value-bind (frames fm p) (xsc4-run '())
    (declare (ignore frames))
    (let ((scene (xf::scene-producer-scene p)))
      (check "xsc5 H2: the style element rides the full frame as content, the root's first item, its white space collapsed"
             '("scene" "style" t t)
             (let ((item (find "scene~e1" scene :key #'first :test #'string=)))
               (list (second item) (third item) (and (search ".node.selected { stroke: #3182ce" (fifth item)) t)
                     (string= (fifth item) (xf::scene-style-collapse (fifth item)))))
             :test #'equal)
      (check "xsc5 H2: node, port out, the label and the badge take the sheet's look"
             '(("#ffffff" "#4a5568" "1.5") ("#48bb78" "none") ("#1a202c" "Helvetica" "middle") ("#c53030" "10" "end"))
             (list (xsc5-look scene "nodes~i2~e2" "fill" "stroke" "stroke-width")
                   (xsc5-look scene "nodes~i2~e4" "fill" "stroke")
                   (xsc5-look scene "nodes~i2~e3" "fill" "font-family" "text-anchor")
                   (xsc5-look scene "nodes~i2~e6" "fill" "font-size" "text-anchor"))
             :test #'equal)
      ;; prediction 2: a frame that sets a class changes the look, no other op
      (let ((frame (xf:scene-handle-events p (xsc4-events "<gesture ending='select-node' target='nodes~i2~e1'><with name='s:item' ref='nodes~i2'/></gesture>"))))
        (check "xsc5 H2: selecting a is one op, a set of its rect's class, and the rect's stroke changes"
               '((("set" "nodes~i2~e2")) ("#3182ce" "3") ("#4a5568" "1.5"))
               (list (xsc1-ops frame)
                     (xsc5-look (xf::scene-producer-scene p) "nodes~i2~e2" "stroke" "stroke-width")
                     (xsc5-look (xf::scene-producer-scene p) "nodes~i3~e2" "stroke" "stroke-width"))
               :test #'equal))
      ;; prediction 3: a substrate override restyles with no recompile
      (let* ((dir (uiop:ensure-directory-pathname
                   (merge-pathnames (format nil "xsc5-~36r/" (random (expt 36 8) (make-random-state t)))
                                    (uiop:temporary-directory))))
             (default (xf:scene-substrate-to-string (xsc1-parse (xsc2-source)))))
        (ensure-directories-exist dir)
        (xsc3-write dir "default.xml" default)
        (xsc3-write dir "look.xml" (xsc3-substrate "default.xml" (xsc5-restyled-root default +xsc5-sheet-b+)))
        (check "xsc5 H2: the override is a valid substrate on its own"
               t (xsc2-valid-p (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "xsl/substrate.rnc")
                               (uiop:read-file-string (merge-pathnames "look.xml" dir))))
        (let ((revision (xf:scene-producer-revision p)))
          (setf (xf::scene-producer-substrate p) (xf:load-scene-substrate (merge-pathnames "look.xml" dir)))
          (let ((frame (xf:scene-next-frame p)) (scene (xf::scene-producer-scene p)))
            (check "xsc5 H2: the running form restyled by its substrate: one frame, one op, the style's content; the same FormModel, never recompiled"
                   (list (1+ revision) '(("content" "scene~e1")) t)
                   (list (xf:scene-producer-revision p) (xsc1-ops frame) (eq fm (xf::scene-producer-fm p)))
                   :test #'equal)
            (check "xsc5 H2: the restyled look: a's rect keeps its selected stroke in the new colour, b's takes the new fill, the edge the new stroke"
                   '(("#fefcbf" "#c05621") ("#fefcbf" "#975a16") ("#975a16"))
                   (list (xsc5-look scene "nodes~i2~e2" "fill" "stroke")
                         (xsc5-look scene "nodes~i3~e2" "fill" "stroke")
                         (xsc5-look scene "edges~i1~e1" "stroke"))
                   :test #'equal)))
        ;; refused at render: no frame carries a sheet outside the subset
        (xsc3-write dir "bad.xml" (xsc3-substrate "default.xml" (xsc5-restyled-root default ".node { fill: red !important }")))
        (let ((revision (xf:scene-producer-revision p)))
          (setf (xf::scene-producer-substrate p) (xf:load-scene-substrate (merge-pathnames "bad.xml" dir)))
          (check "xsc5 H2: an override outside the subset is refused when the scene is rendered, and no frame is numbered"
                 (list t revision)
                 (list (handler-case (progn (xf:scene-next-frame p) nil) (xf:scene-style-refused () t))
                       (xf:scene-producer-revision p))
                 :test #'equal))
        (uiop:delete-directory-tree dir :validate t))))
  ;; planted: without its rule, the badge is the label's colour
  (check "xsc5 H2 (planted): the badge's colour is the sheet's .badge rule: without it, the label's"
         "#1a202c"
         (let ((items (list (list "p" nil "g" '() nil)
                            (list "s" "p" "style" '() "text { fill: #1a202c }")
                            (list "x" "p" "text" '(("class" . "badge")) nil))))
           (cdr (assoc "fill" (gethash "x" (xf:scene-resolved-styles items)) :test #'string=)))))
