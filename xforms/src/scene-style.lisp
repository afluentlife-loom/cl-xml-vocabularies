;;;; xforms/src/scene-style.lisp — the scene's STYLE ELEMENT (internal record of 2026-11-15 H2;
;;;; the note docs/backlog/xforms-scene.xhtml §3.2).
;;;;
;;;; Presentation by class. An SVG `style' element in the scene substrate
;;;; holds a CSS SUBSET, which the authored scene carries into the full frame
;;;; as element content, like any other SVG element's text. A player
;;;; resolves each item's look against it, and a frame that sets a class
;;;; changes the look with no other op. Every part of the subset fits on a
;;;; page of any platform's player:
;;;; - a style sheet is rules and /* comments */;
;;;; - a rule is selectors separated by commas, then { declarations };
;;;; - a selector is a compound: an SVG element type, one or more .class, or
;;;;   a type then classes. No combinator, id, attribute, pseudo-class or
;;;;   universal selector;
;;;; - a declaration is PROPERTY: VALUE, separated by ;. PROPERTY is one of
;;;;   +SCENE-STYLE-PROPERTIES+, with no !important. A colour is none,
;;;;   #rgb, #rrggbb or a CSS basic colour keyword (CSS Color 3 §4.1); a
;;;;   number is decimal digits, optionally px;
;;;; - the cascade (CSS 2.1 §6.4.3, SVG 1.1 §6.4). The declaration whose
;;;;   matching selector is most specific wins (more classes, then a type),
;;;;   the later one on a tie. A style sheet beats a presentation attribute.
;;;;   An inherited property with neither takes the parent's resolved value;
;;;;   any other takes its initial value.
;;;; - several style elements are one sheet, in document order.
;;;; Values are compared as written, white space collapsed. Anything outside
;;;; the subset is refused (SCENE-STYLE-REFUSED) when the authored scene is
;;;; rendered, so no player ever meets it.

(in-package #:cl-xml-vocabularies-xforms)

(defparameter +scene-style-properties+
  '(("display" nil "inline" ("inline" "none"))
    ("fill" t "black" :colour)
    ("fill-opacity" t "1" :number)
    ("font-family" t "sans-serif" :text)
    ("font-size" t "16" :number)
    ("font-style" t "normal" ("normal" "italic"))
    ("font-weight" t "normal" ("normal" "bold"))
    ("opacity" nil "1" :number)
    ("stroke" t "none" :colour)
    ("stroke-dasharray" t "none" :dash)
    ("stroke-linecap" t "butt" ("butt" "round" "square"))
    ("stroke-linejoin" t "miter" ("miter" "round" "bevel"))
    ("stroke-opacity" t "1" :number)
    ("stroke-width" t "1" :number)
    ("text-anchor" t "start" ("start" "middle" "end"))
    ("visibility" t "visible" ("visible" "hidden" "collapse")))
  "The style subset's properties, in codepoint order: (NAME INHERITED INITIAL
   KIND). KIND is :colour, :number, :dash (none, or numbers), :text, or the
   list of keywords allowed. Inheritance and initial values are SVG 1.1's
   property index; font-family's initial value is the UA's, fixed here so
   every player agrees.")

(defparameter +scene-style-colour-keywords+
  '("aqua" "black" "blue" "fuchsia" "gray" "green" "lime" "maroon"
    "navy" "olive" "purple" "red" "silver" "teal" "white" "yellow")
  "CSS Color 3 §4.1's basic colour keywords, the subset's only names.")

(define-condition scene-style-refused (error)
  ((reason :initarg :reason :reader scene-style-refused-reason))
  (:report (lambda (c s) (format s "scene style refused: ~a" (scene-style-refused-reason c))))
  (:documentation "A style element's text outside the scene's CSS subset
   (internal record of 2026-11-15 H2): signalled when the authored scene is rendered, so no
   frame carries it."))

(defun scene-style-refuse (control &rest args)
  (error 'scene-style-refused :reason (apply #'format nil control args)))

(defun scene-style-space-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun scene-style-collapse (string)
  "STRING trimmed, each run of white space inside it one space."
  (with-output-to-string (o)
    (let ((pending nil) (started nil))
      (loop for c across string
            do (if (scene-style-space-p c)
                   (setf pending started)
                   (progn (when pending (write-char #\Space o))
                          (setf pending nil started t)
                          (write-char c o)))))))

(defun scene-style-split (string char)
  "STRING's pieces between each CHAR, empty ones kept."
  (loop with start = 0
        for pos = (position char string :start start)
        collect (subseq string start pos)
        while pos do (setf start (1+ pos))))

(defun scene-style-strip-comments (text)
  "TEXT with each /* comment */ a space; an unterminated one is refused."
  (with-output-to-string (o)
    (loop with i = 0 and n = (length text)
          while (< i n)
          do (if (and (< (1+ i) n) (char= (char text i) #\/) (char= (char text (1+ i)) #\*))
                 (let ((end (search "*/" text :start2 (+ i 2))))
                   (unless end (scene-style-refuse "an unterminated comment"))
                   (write-char #\Space o)
                   (setf i (+ end 2)))
                 (progn (write-char (char text i) o) (incf i))))))

(defun scene-style-name-p (string &key type)
  "STRING an ASCII name: letters, digits, - and _, not starting with a digit
   (a TYPE starts with a letter)."
  (flet ((namechar (c) (and (char< c (code-char 128)) (or (alphanumericp c) (char= c #\-) (char= c #\_)))))
    (and (plusp (length string))
         (every #'namechar string)
         (if type (alpha-char-p (char string 0)) (not (digit-char-p (char string 0)))))))

(defun scene-style-selector (text)
  "TEXT, one selector, as (TYPE CLASSES): TYPE an element type or NIL,
   CLASSES the class names it requires. Anything but a compound of a type
   and classes is refused."
  (let* ((selector (scene-style-collapse text))
         (parts (scene-style-split selector #\.))
         (type (first parts)) (classes (rest parts)))
    (unless (and (or (string= type "") (scene-style-name-p type :type t))
                 (every #'scene-style-name-p classes)
                 (or (string/= type "") classes))
      (scene-style-refuse "a selector outside the subset (a type and .classes only): ~s" selector))
    (list (if (string= type "") nil type) classes)))

(defun scene-style-number-p (string)
  "STRING digits, optionally a point and more, optionally px."
  (let* ((s (if (and (> (length string) 2) (string= "px" string :start2 (- (length string) 2)))
                (subseq string 0 (- (length string) 2))
                string))
         (dot (position #\. s))
         (whole (subseq s 0 (or dot (length s))))
         (frac (if dot (subseq s (1+ dot)) "")))
    (and (plusp (length s))
         (every #'digit-char-p whole) (every #'digit-char-p frac)
         (or (plusp (length whole)) (plusp (length frac)))
         (or (null dot) (plusp (length frac))))))

(defun scene-style-value-p (kind value)
  "VALUE one the subset allows for a property of KIND."
  (cond ((listp kind) (and (member value kind :test #'string=) t))
        ((eq kind :colour)
         (or (string= value "none")
             (and (member value +scene-style-colour-keywords+ :test #'string=) t)
             (and (member (length value) '(4 7)) (char= (char value 0) #\#)
                  (every (lambda (c) (digit-char-p c 16)) (subseq value 1)))))
        ((eq kind :number) (scene-style-number-p value))
        ((eq kind :dash)
         (or (string= value "none")
             (let ((numbers (remove "" (scene-style-split (substitute #\Space #\, value) #\Space) :test #'string=)))
               (and numbers (every #'scene-style-number-p numbers)))))
        ((eq kind :text) (plusp (length value)))))

(defun scene-style-declaration (text)
  "TEXT, one declaration, as (PROPERTY . VALUE); outside the subset, refused."
  (let ((colon (position #\: text)))
    (unless colon (scene-style-refuse "a declaration with no colon: ~s" (scene-style-collapse text)))
    (let* ((property (scene-style-collapse (subseq text 0 colon)))
           (value (scene-style-collapse (subseq text (1+ colon))))
           (entry (assoc property +scene-style-properties+ :test #'string=)))
      (unless entry (scene-style-refuse "a property outside the subset: ~s" property))
      (when (find #\! value) (scene-style-refuse "~a: !important is outside the subset" property))
      ;; decision of 2026-11-15 (David, relayed 2026-11-15): url() stays outside the
      ;; subset, refused by name in any letter case, as svg-syntax now reads
      ;; URL( as url( (decision of 2026-11-14)
      (when (search "url(" value :test #'char-equal)
        (scene-style-refuse "~a: url() is outside the subset" property))
      (unless (scene-style-value-p (fourth entry) value)
        (scene-style-refuse "~a: ~s is not a value the subset allows" property value))
      (cons property value))))

(defun parse-scene-style (text)
  "TEXT, a style sheet in the scene's subset, as its declarations in order:
   one (TYPE CLASSES SPECIFICITY PROPERTY VALUE) per selector of each
   declaration, SPECIFICITY (number-of-classes type-p). Anything outside the
   subset signals SCENE-STYLE-REFUSED."
  (let ((s (scene-style-strip-comments text)) (i 0) (out '()))
    (loop
      (let ((open (position #\{ s :start i)))
        (unless open
          (unless (every #'scene-style-space-p (subseq s i))
            (scene-style-refuse "text outside a rule: ~s" (scene-style-collapse (subseq s i))))
          (return (nreverse out)))
        (let ((close (position #\} s :start open))
              (selectors (subseq s i open)))
          (unless close (scene-style-refuse "a rule with no closing brace"))
          (when (find #\@ selectors) (scene-style-refuse "an at-rule is outside the subset"))
          (when (find #\} selectors) (scene-style-refuse "a closing brace with no rule"))
          (let ((block (subseq s (1+ open) close)))
            (when (find #\{ block) (scene-style-refuse "a nested block is outside the subset"))
            (let ((sels (mapcar #'scene-style-selector (scene-style-split selectors #\,))))
              (dolist (d (scene-style-split block #\;))
                (unless (every #'scene-style-space-p d)
                  (destructuring-bind (property . value) (scene-style-declaration d)
                    (dolist (sel sels)
                      (push (list (first sel) (second sel)
                                  (list (length (second sel)) (if (first sel) 1 0))
                                  property value)
                            out)))))))
          (setf i (1+ close)))))))

(defun scene-style-classes (attrs)
  "The class names of an item with attributes ATTRS (an alist)."
  (remove "" (scene-style-split (scene-style-collapse (or (cdr (assoc "class" attrs :test #'string=)) "")) #\Space)
          :test #'string=))

(defun scene-resolved-styles (items)
  "Each of ITEMS' resolved look, by the subset's cascade: a hash from id to
   an alist of every property of +SCENE-STYLE-PROPERTIES+, in its order.
   ITEMS are scene items (ID PARENT NAME ATTRS TEXT) in document order, a
   parent before its children, as FORM-SCENE returns them; the sheet is the
   text of every `style' item, in that order. A headless player's look,
   and the oracle a native player's resolver is compared with."
  (let ((sheet (parse-scene-style
                (format nil "~{~a~%~}"
                        (loop for (nil nil name nil text) in items
                              when (string= name "style") collect (or text "")))))
        (looks (make-hash-table :test #'equal)))
    (flet ((more-specific-p (a b)
             (or (> (first a) (first b))
                 (and (= (first a) (first b)) (> (second a) (second b))))))
      (dolist (item items looks)
        (destructuring-bind (id parent name attrs text) item
          (declare (ignore text))
          (let ((classes (scene-style-classes attrs))
                (inherited (and parent (gethash parent looks))))
            (setf (gethash id looks)
                  (loop for (property inheritp initial) in +scene-style-properties+
                        collect
                        (cons property
                              (let ((best nil))
                                ;; the sheet is in order: a later declaration as
                                ;; specific as the best so far replaces it
                                (dolist (d sheet)
                                  (when (and (string= (fourth d) property)
                                             (or (null (first d)) (string= (first d) name))
                                             (subsetp (second d) classes :test #'string=)
                                             (or (null best) (not (more-specific-p (third best) (third d)))))
                                    (setf best d)))
                                (let ((attribute (assoc property attrs :test #'string=)))
                                  (cond (best (fifth best))
                                        (attribute (scene-style-collapse (cdr attribute)))
                                        ((and inheritp inherited)
                                         (cdr (assoc property inherited :test #'string=)))
                                        (t initial)))))))))))))
