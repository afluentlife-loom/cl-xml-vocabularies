;;;; xforms/test/xuk1-uikit-emitter.lisp — the UIKit storyboard emitter
;;;; (xforms/emit/uikit.xsl, 2026-10-22), for selvedge-remote's clients.
;;;;
;;;; On one form holding every kind the emitter shapes (input, secret,
;;;; textarea, output, trigger, submit, a bound group with a control inside)
;;;; and three it does not (range, select1, repeat):
;;;;   1. THE BINDINGS — every runtime attribute the storyboard writes, as
;;;;      (key path . value), written by hand from the shapes uikit.xsl's
;;;;      header gives: each key spelled as a KVC key (first-name is
;;;;      firstName), the model's remoteName;
;;;;   2. NEVER SILENTLY THINNED — a comment for each element not emitted,
;;;;      naming its kind;
;;;;   3. A WELL-FORMED DOCUMENT FOR INTERFACE BUILDER — every outlet's
;;;;      destination is an element of the document, no id is used twice,
;;;;      secure entry on the secret's field only, every class named
;;;;      SelvedgeRemote's;
;;;;   4. THE REPORT — the conformance output, each element's status;
;;;;   5. LIVE, where xcrun finds ibtool — ibtool compiles the storyboard
;;;;      without error or warning (the Apple M5 Max machine's own Interface Builder;
;;;;      elsewhere each live cell a skip naming ibtool, in the population
;;;;      on every host: internal record of 2026-11-18, decision of 2026-11-17).

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xuk1-form ()
  (nav:parse-xml
   (coerce "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:d='urn:xuk1'><h:head><xf:model><xf:instance><d:b><d:first-name/><d:pw/><d:note/><d:n>1</d:n><d:c>x</d:c><d:i><d:v/></d:i></d:b></xf:instance><xf:submission id='s'/></xf:model></h:head><h:body>
<xf:input id='first-name' ref='d:first-name'><xf:label>First name</xf:label></xf:input>
<xf:secret id='pw' ref='d:pw'><xf:label>Password</xf:label></xf:secret>
<xf:textarea id='note' ref='d:note'><xf:label>Note</xf:label></xf:textarea>
<xf:output id='echo' ref='d:first-name'><xf:label>Echo</xf:label></xf:output>
<xf:trigger id='go'><xf:label>Go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:note'>gone</xf:setvalue></xf:trigger>
<xf:submit id='send' submission='s'><xf:label>Send</xf:label></xf:submit>
<xf:group id='g' ref='.'><xf:label>G</xf:label><xf:input id='inner' ref='d:first-name'><xf:label>Inner</xf:label></xf:input></xf:group>
<xf:range id='n' ref='d:n' start='0' end='10' step='1'><xf:label>N</xf:label></xf:range>
<xf:select1 id='c' ref='d:c'><xf:label>C</xf:label><xf:item><xf:label>X</xf:label><xf:value>x</xf:value></xf:item></xf:select1>
<xf:repeat id='r' nodeset='d:i'><xf:input ref='d:v'><xf:label>V</xf:label></xf:input></xf:repeat>
</h:body></h:html>"
           '(simple-array character (*)))))

(defparameter +xuk1-bindings+
  '(;; the model the scene's views are bound to
    ("remoteName" . "xuk1")
    ;; input: its field's value, readonly, validity; its hint; its row's relevance
    ("bindKeyPath" . "firstName") ("bindReadonlyKeyPath" . "firstNameReadonly")
    ("bindValidityKeyPath" . "firstNameValidity") ("bindKeyPath" . "firstNameHint")
    ("bindRelevantKeyPath" . "firstNameRelevant")
    ;; secret and textarea: the same shape
    ("bindKeyPath" . "pw") ("bindReadonlyKeyPath" . "pwReadonly")
    ("bindValidityKeyPath" . "pwValidity") ("bindKeyPath" . "pwHint")
    ("bindRelevantKeyPath" . "pwRelevant")
    ("bindKeyPath" . "note") ("bindReadonlyKeyPath" . "noteReadonly")
    ("bindValidityKeyPath" . "noteValidity") ("bindKeyPath" . "noteHint")
    ("bindRelevantKeyPath" . "noteRelevant")
    ;; output: its value and validity; its row's relevance
    ("bindKeyPath" . "echo") ("bindValidityKeyPath" . "echoValidity")
    ("bindRelevantKeyPath" . "echoRelevant")
    ;; range: the slider on the position key, readonly by its own key (one
    ;; controller per parameter); no value label or stepper; hint; row;
    ;; the holding spinner, shown while the client waits for a late state
    ("bindKeyPath" . "nPosition")
    ("bindReadonlyKeyPath" . "nPositionReadonly") ("bindKeyPath" . "nHint")
    ("bindRelevantKeyPath" . "nRelevant")
    ("bindKeyPath" . "nPositionWaiting")
    ;; the marks above its slider: the row on the position key, each mark
    ;; its value; the current mark's label as large as a value label
    ("bindMarksKeyPath" . "nPosition") ("bindCurrentTextStyle" . "UICTFontTextStyleTitle3")
    ("bindMarkValue" . "0") ("bindMarkValue" . "1") ("bindMarkValue" . "2") ("bindMarkValue" . "3")
    ("bindMarkValue" . "4") ("bindMarkValue" . "5") ("bindMarkValue" . "6") ("bindMarkValue" . "7")
    ("bindMarkValue" . "8") ("bindMarkValue" . "9") ("bindMarkValue" . "10")
    ;; trigger: its action; submit: enabled by submittable
    ("bindAction" . "go") ("bindEnabledKeyPath" . "submittable")
    ;; an input's or secret's Return: DOMActivate on it (not a textarea's)
    ("bindAction" . "firstNameActivate") ("bindAction" . "pwActivate")
    ("bindAction" . "innerActivate")
    ;; a bound group: its relevance, and its control as at top level
    ("bindRelevantKeyPath" . "gRelevant")
    ("bindKeyPath" . "inner") ("bindReadonlyKeyPath" . "innerReadonly")
    ("bindValidityKeyPath" . "innerValidity") ("bindKeyPath" . "innerHint")
    ("bindRelevantKeyPath" . "innerRelevant")
    ;; each control's row: who else is changing it
    ("bindKeyPath" . "firstNameBy") ("bindKeyPath" . "pwBy") ("bindKeyPath" . "noteBy")
    ("bindKeyPath" . "echoBy") ("bindKeyPath" . "nBy") ("bindKeyPath" . "innerBy"))
  "Every runtime attribute the storyboard should write, as (KEY-PATH .
   VALUE), written by hand from uikit.xsl's header.")

(defparameter +xuk1-conformance+
  '(("first-name" "emitted") ("pw" "emitted") ("note" "limited") ("echo" "emitted")
    ("go" "emitted") ("send" "limited") ("g" "emitted") ("inner" "emitted")
    ("n" "emitted") ("c" "not-emitted") ("r" "not-emitted"))
  "(KEY STATUS) for the elements with ids, from uikit.xsl's shapes: textarea
   one line, submit not run, range emitted (it has a start, an end and a
   step), select1 and repeat not emitted.")

(defun xuk1-elements (node)
  "NODE's element descendants, document order."
  (loop for child in (nav:child-nodes node)
        when (eq (nav:node-type child) :element)
          append (cons child (xuk1-elements child))))

(defun xuk1-attribute (element name)
  (let ((a (find name (nav:attributes element) :key #'nav:local-name :test #'string=)))
    (and a (nav:string-value a))))

(defun xuk1-comments (node)
  "The text of every comment below NODE."
  (loop for child in (nav:child-nodes node)
        append (if (eq (nav:node-type child) :comment)
                   (list (nav:string-value child))
                   (xuk1-comments child))))

(defun xuk1-storyboard ()
  (xf:emit-uikit (xf:compile-form (xuk1-form)) :remote-name "xuk1" :title "XUK1"))

(defun xuk1-bindings (document)
  (sort (loop for e in (xuk1-elements document)
              when (string= (nav:local-name e) "userDefinedRuntimeAttribute")
                collect (cons (xuk1-attribute e "keyPath") (xuk1-attribute e "value")))
        #'string< :key (lambda (pair) (format nil "~a ~a" (car pair) (cdr pair)))))

(defun xuk1-unemitted-kinds (document)
  (loop for text in (xuk1-comments document)
        for at = (search "not emitted: " text)
        when at
          collect (let ((rest (string-trim " " (subseq text (+ at 13)))))
                    (subseq rest 0 (position #\Space rest)))))

(defun xuk1-document-checks (document)
  "(OUTLETS-RESOLVE IDS-UNIQUE SECURE-FIELDS MODULES): every outlet's
   destination an id of the document; no id twice; the ids of the fields
   with secure entry; the set of customModules."
  (let* ((elements (xuk1-elements document))
         (ids (remove nil (mapcar (lambda (e) (xuk1-attribute e "id")) elements))))
    (list (every (lambda (e)
                   (or (string/= (nav:local-name e) "outlet")
                       (member (xuk1-attribute e "destination") ids :test #'string=)))
                 elements)
          (= (length ids) (length (remove-duplicates ids :test #'string=)))
          (loop for e in elements
                when (and (string= (nav:local-name e) "textField")
                          (find-if (lambda (c) (and (string= (nav:local-name c) "textInputTraits")
                                                    (equal (xuk1-attribute c "secureTextEntry") "YES")))
                                   (xuk1-elements e)))
                  collect (xuk1-attribute e "id"))
          (remove-duplicates (remove nil (mapcar (lambda (e) (xuk1-attribute e "customModule")) elements))
                             :test #'string=))))

(defun xuk1-text-traits-form ()
  "A form of every inputmode case: none, titleCase, upper case spelled in
   capitals (the tokens are case-insensitive), startUpper with predictOn on
   a textarea, predictOn withdrawn by predictOff, and a secret. XCO1 reads
   it too."
  (nav:parse-xml
   (coerce "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:d='urn:xuk1'><h:head><xf:model><xf:instance><d:b><d:a/><d:b/><d:c/><d:d/><d:e/><d:f/></d:b></xf:instance></xf:model></h:head><h:body>
<xf:input id='plain' ref='d:a'><xf:label>Plain</xf:label></xf:input>
<xf:input id='name' ref='d:b' inputmode='latin titleCase'><xf:label>Name</xf:label></xf:input>
<xf:input id='code' ref='d:c' inputmode='UPPERCASE'><xf:label>Code</xf:label></xf:input>
<xf:textarea id='prose' ref='d:d' inputmode='startUpper predictOn'><xf:label>Prose</xf:label></xf:textarea>
<xf:input id='quiet' ref='d:e' inputmode='predictOn predictOff'><xf:label>Quiet</xf:label></xf:input>
<xf:secret id='pw' ref='d:f'><xf:label>Password</xf:label></xf:secret>
</h:body></h:html>"
           '(simple-array character (*)))))

(defun xuk1-text-traits (&optional (form (xuk1-text-traits-form)))
  "Each text field's (ID AUTOCAPITALIZATION AUTOCORRECTION SPELL-CHECKING),
   as its textInputTraits write them, on FORM."
  (let ((document (nav:parse-xml (coerce (xf:emit-uikit (xf:compile-form form) :remote-name "xuk1")
                                         '(simple-array character (*))))))
    (loop for e in (xuk1-elements document)
          when (string= (nav:local-name e) "textField")
            collect (let ((traits (find "textInputTraits" (xuk1-elements e)
                                        :key #'nav:local-name :test #'string=)))
                      (list (xuk1-attribute e "id")
                            (xuk1-attribute traits "autocapitalizationType")
                            (xuk1-attribute traits "autocorrectionType")
                            (xuk1-attribute traits "spellCheckingType"))))))

(defun xuk1-ibtool (storyboard)
  "ibtool's report on STORYBOARD compiled, as (EXIT-CODE OUTPUT)."
  (uiop:with-temporary-file (:pathname source :type "storyboard" :keep nil)
    (with-open-file (out source :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string storyboard out))
    (let ((compiled (make-pathname :type "storyboardc" :defaults source)))
      (unwind-protect
           (multiple-value-bind (output error code)
               (uiop:run-program (list "xcrun" "ibtool" "--errors" "--warnings"
                                       "--output-format" "human-readable-text"
                                       "--target-device" "ipad" "--minimum-deployment-target" "17.6"
                                       "--compile" (uiop:native-namestring compiled)
                                       (uiop:native-namestring source))
                                 :output :string :error-output :string :ignore-error-status t)
             (list code (string-trim '(#\Space #\Newline) (concatenate 'string output error))))
        (uiop:delete-directory-tree (uiop:ensure-directory-pathname compiled)
                                    :validate t :if-does-not-exist :ignore)))))

(defun xuk1-ibtool-absent ()
  "NIL when this host has Interface Builder's ibtool — `xcrun --find
   ibtool' finds it, and it is not among *FE1-HIDDEN-TOOLS* — else the
   facility HOST-CHECK names in the skip. Asked of xcrun, not `which'
   (FE1-TOOL): Command Line Tools without Xcode put a /usr/bin/ibtool shim
   on the path whose every run is `xcrun: error: unable to find utility
   \"ibtool\"' (exit 72). Until internal record of 2026-11-18 (decision of 2026-11-17) the live cells
   asked only UIOP:OS-MACOSX-P, so such a Mac — the x86-64 Intel Mac — failed all
   five, and a host that is no Mac left three of them out of the
   population."
  (unless (and (not (member "ibtool" *fe1-hidden-tools* :test #'string=))
               (eql 0 (ignore-errors
                       (nth-value 2 (uiop:run-program '("xcrun" "--find" "ibtool")
                                                      :output nil :error-output nil
                                                      :ignore-error-status t)))))
    "ibtool (xcrun --find ibtool)"))

(defun test-xquery-reader-xuk1-uikit-emitter ()
  "The UIKit storyboard emitter (2026-10-22): its bindings, what it leaves
   out and says so, a document Interface Builder takes, its report, and
   ibtool's verdict."
  (format t "~%--- XUK1: the UIKit storyboard emitter ---~%")
  (let ((document (handler-case (nav:parse-xml (coerce (xuk1-storyboard) '(simple-array character (*))))
                    (error (e) (check (format nil "xuk1 the storyboard (raised: ~a)" e) t nil) nil))))
    (when document
      (xi2-check "xuk1 bindings: every runtime attribute, each key spelled as a KVC key"
                 (sort (copy-list +xuk1-bindings+) #'string<
                       :key (lambda (pair) (format nil "~a ~a" (car pair) (cdr pair))))
                 (lambda () (xuk1-bindings document)))
      (xi2-check "xuk1 never silently thinned: a comment names each element not emitted"
                 '("select1" "repeat") (lambda () (xuk1-unemitted-kinds document)))
      (xi2-check "xuk1 range: the slider's bounds are the range's, and no stepper beside it"
                 '(("slider" "0" "10" nil))
                 (lambda ()
                   (loop for e in (xuk1-elements document)
                         for name = (nav:local-name e)
                         when (and (member name '("slider" "stepper") :test #'string=)
                                   (search "-n-" (xuk1-attribute e "id")))
                           collect (list name
                                         (or (xuk1-attribute e "minValue") (xuk1-attribute e "minimumValue"))
                                         (or (xuk1-attribute e "maxValue") (xuk1-attribute e "maximumValue"))
                                         (xuk1-attribute e "stepValue")))))
      (xi2-check "xuk1 range marks: 0 to 10 by 1 is eleven values, a mark over the slider for each, a tick and a label of its value: the lowest and highest show their labels, the nine between their ticks"
                 '(11 ("0" "10") 9)
                 (lambda ()
                   (flet ((with-id (pattern)
                            (remove-if-not (lambda (e) (let ((id (xuk1-attribute e "id")))
                                                         (and id (cl-ppcre:scan pattern id))))
                                           (xuk1-elements document))))
                     (let ((labels (with-id "^xf-n-value-[0-9]+$")))
                       (list (length (with-id "^xf-n-tick-[0-9]+$"))
                             (mapcar (lambda (e) (xuk1-attribute e "text"))
                                     (remove-if (lambda (e) (xuk1-attribute e "hidden")) labels))
                             (count-if (lambda (e) (xuk1-attribute e "hidden")) labels))))))
      (xi2-check "xuk1 Interface Builder: outlets resolve, ids unique, secure entry on the secret only, every class SelvedgeRemote's"
                 '(t t ("xf-pw-field") ("SelvedgeRemote"))
                 (lambda () (xuk1-document-checks document)))))
  (xi2-check "xuk1 text input: capitalization and correction only when the inputmode asks (XForms 1.1 Appendix E.3.2; the porting spec's Text Input)"
             '(("xf-plain-field" nil "no" "no") ("xf-name-field" "words" "no" "no")
               ("xf-code-field" "allCharacters" "no" "no") ("xf-prose-field" "sentences" "yes" "yes")
               ("xf-quiet-field" nil "no" "no") ("xf-pw-field" nil "no" "no"))
             #'xuk1-text-traits)
  (xi2-check "xuk1 the report: each element's status"
             +xuk1-conformance+
             (lambda ()
               (let ((report (nav:parse-xml (coerce (xf:emit-uikit (xf:compile-form (xuk1-form)) :output :conformance)
                                                    '(simple-array character (*))))))
                 (loop for e in (xuk1-elements report)
                       for key = (xuk1-attribute e "key")
                       when (and (string= (nav:local-name e) "element")
                                 (assoc key +xuk1-conformance+ :test #'string=))
                         collect (list key (xuk1-attribute e "status"))))))
  (let ((marked (xf:emit-uikit (xf:compile-form (xuk1-form)) :remote-name "xuk1" :marker "t1")))
    (xi2-check "xuk1 marker: a controller named ui@t1, the stack's bindController, so any client watches it"
               '(("ui@t1") t)
               (lambda ()
                 (let* ((document (nav:parse-xml (coerce marked '(simple-array character (*)))))
                        (elements (xuk1-elements document)))
                   (list (loop for e in elements
                               when (and (string= (nav:local-name e) "userDefinedRuntimeAttribute")
                                         (equal (xuk1-attribute e "keyPath") "remoteName")
                                         (equal (xuk1-attribute e "value") "ui@t1"))
                                 collect (xuk1-attribute e "value"))
                         (and (find-if (lambda (e) (and (string= (nav:local-name e) "outlet")
                                                        (equal (xuk1-attribute e "id") "xf-stack-marker")
                                                        (equal (xuk1-attribute e "destination") "xf-marker")))
                                       elements)
                              t)))))
    ;; each live cell a skip by name where ibtool is absent (internal record of 2026-11-18)
    (host-check (xuk1-ibtool-absent)
                "xuk1 marker live: ibtool compiles the marked storyboard, no error or warning"
                '(0 "") (lambda () (xuk1-ibtool marked))))
  (let ((inspecting (xf:emit-uikit (xf:compile-form (xuk1-form)) :remote-name "xuk1"
                                                                  :version "xuk1 1.2.3" :inspect t)))
    (xi2-check "xuk1 version and inspect: the version under the form, the app's bound to the client's session; the instance bound below it"
               '("xuk1 1.2.3" ("appVersion" "xformsInstance") "xf-session" "session")
               (lambda ()
                 (let ((elements (xuk1-elements (nav:parse-xml (coerce inspecting '(simple-array character (*)))))))
                   (list (loop for e in elements
                               when (equal (xuk1-attribute e "id") "xf-version")
                                 return (xuk1-attribute e "text"))
                         (sort (loop for e in elements
                                     for value = (xuk1-attribute e "value")
                                     when (and (equal (xuk1-attribute e "keyPath") "bindKeyPath")
                                               (member value '("xformsSource" "xformsInstance" "appVersion")
                                                       :test #'equal))
                                       collect value)
                               #'string<)
                         (loop for e in elements
                               when (equal (xuk1-attribute e "id") "xf-app-version-model")
                                 return (xuk1-attribute e "destination"))
                         (loop for e in elements
                               when (equal (xuk1-attribute e "keyPath") "remoteName")
                                 when (equal (xuk1-attribute e "value") "session")
                                   return "session")))))
    (host-check (xuk1-ibtool-absent)
                "xuk1 inspect live: ibtool compiles the scrolling, inspecting storyboard, no error or warning"
                '(0 "") (lambda () (xuk1-ibtool inspecting))))
  (let* ((selecting (xf:emit-uikit (xf:compile-form (xuk1-form)) :remote-name "xuk1"
                                                                 :version "xuk1 1.2.3" :select t))
         (elements (xuk1-elements (nav:parse-xml (coerce selecting '(simple-array character (*)))))))
    (xi2-check "xuk1 select: a long press on each control selects it; the settings panel is bound to the session's selection"
               '(t ("end" "label" "shown" "start" "step"))
               (lambda ()
                 (list (let ((actions (loop for e in elements
                                            when (equal (xuk1-attribute e "keyPath") "bindLongPressAction")
                                              collect (xuk1-attribute e "value"))))
                         (and actions (every (lambda (a) (eql 0 (search "select:" a))) actions)
                              (= (length actions) (length (remove-duplicates actions :test #'equal)))))
                       (sort (remove-duplicates
                              (loop for e in elements
                                    for value = (xuk1-attribute e "value")
                                    when (and (member (xuk1-attribute e "keyPath") '("bindKeyPath" "bindRelevantKeyPath")
                                                      :test #'equal)
                                              (member value '("label" "start" "end" "step" "shown") :test #'equal))
                                      collect value)
                              :test #'equal)
                             #'string<))))
    (host-check (xuk1-ibtool-absent)
                "xuk1 select live: ibtool compiles the selecting storyboard, no error or warning"
                '(0 "") (lambda () (xuk1-ibtool selecting))))
  (host-check (xuk1-ibtool-absent)
              "xuk1 live: ibtool compiles the storyboard, no error or warning"
              '(0 "") (lambda () (xuk1-ibtool (xuk1-storyboard)))))

(defun xuk2-form ()
  "A switch of three cases: the first's input toggles to the second on
DOMActivate, as does its trigger, whose label is the input's value (label
ref), and a choice of two fixed items; the second declares its back trigger (appearance sr:back); the third
has none."
  (nav:parse-xml
   (coerce "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:sr='urn:selvedge:rendering' xmlns:d='urn:xuk2'><h:head><xf:model><xf:instance><d:b><d:q/></d:b></xf:instance></xf:model></h:head><h:body>
<xf:switch id='steps'>
<xf:case id='one' selected='true'><xf:input id='q' ref='d:q'><xf:label>Q</xf:label><xf:toggle ev:event='DOMActivate' case='two'/></xf:input><xf:trigger id='go'><xf:label ref='d:q'/><xf:toggle ev:event='DOMActivate' case='two'/></xf:trigger><xf:select1 id='kind' ref='d:q' appearance='full'><xf:label>Kind</xf:label><xf:item><xf:label>Street</xf:label><xf:value>s</xf:value></xf:item><xf:item><xf:label>Rural</xf:label><xf:value>r</xf:value></xf:item></xf:select1></xf:case>
<xf:case id='two'><xf:label>Second step</xf:label><xf:trigger id='back' appearance='sr:back'><xf:label>Back</xf:label><xf:toggle ev:event='DOMActivate' case='one'/></xf:trigger><xf:output id='o' ref='d:q'><xf:label>O</xf:label></xf:output></xf:case>
<xf:case id='three'><xf:output id='p' ref='d:q'><xf:label>P</xf:label></xf:output><xf:input id='road' ref='d:q' appearance='sr:map-street'><xf:label>Road</xf:label></xf:input><xf:trigger id='map' appearance='sr:map'><xf:label>Find on a map</xf:label></xf:trigger></xf:case>
</xf:switch>
</h:body></h:html>"
           '(simple-array character (*)))))

(defun test-xquery-reader-xuk2-uikit-navigation (&key (storyboard (xf:emit-uikit (xf:compile-form (xuk2-form))
                                                                                 :remote-name "xuk2" :title "XUK2")))
  "A switch as navigation (uikit.xsl's A SWITCH, 2026-10-26): its cases as
   scenes under a RemoteNavigationController; a case's back trigger the back
   button, a case without one hiding it; an input's Return its DOMActivate.
   STORYBOARD is the one judged (an older emitter's, to falsify the pins)."
  (format t "~%--- XUK2: a switch as navigation ---~%")
  (xi2-check "xuk2 label from the data, in the model: the trigger's label entry follows the node (LABEL-LINES)"
             '(("go label ") ("go label Hello"))
             (lambda ()
               (let ((fm (xf:make-form-model (xuk2-form))))
                 (flet ((label-entries () (remove-if-not (lambda (l) (eql 0 (search "go label" l)))
                                                         (xf:form-structure-lines fm))))
                   (let ((before (label-entries)))
                     (xf:form-model-input fm (getf (find "q" (xf:control-states fm)
                                                         :key (lambda (s) (getf s :key)) :test #'equal)
                                                   :node)
                                          "Hello")
                     (list before (label-entries)))))))
  (let* ((document (nav:parse-xml (coerce storyboard '(simple-array character (*)))))
         (elements (xuk1-elements document)))
    (flet ((attributes (element-name attribute)
             (loop for e in elements
                   when (string= (nav:local-name e) element-name)
                     collect (xuk1-attribute e attribute)))
           (runtime (key-path)
             (loop for e in elements
                   when (and (string= (nav:local-name e) "userDefinedRuntimeAttribute")
                             (equal (xuk1-attribute e "keyPath") key-path))
                     collect (xuk1-attribute e "value"))))
      (xi2-check "xuk2 switch/case -> scenes: a navigation controller first, watching xuk2.navigator, its root the selected case's scene, a scene per case"
                 '("xf-nav" ("RemoteNavigationController") "xuk2.navigator" ("xf-scene-one")
                   ("Form-one" "Form-two" "Form-three"))
                 (lambda ()
                   (list (xuk1-attribute (first (remove-if-not (lambda (e) (string= (nav:local-name e) "document"))
                                                               elements))
                                         "initialViewController")
                         (attributes "navigationController" "customClass")
                         (find "xuk2.navigator" (runtime "remoteName") :test #'equal)
                         (loop for e in elements
                               when (and (string= (nav:local-name e) "segue")
                                         (equal (xuk1-attribute e "relationship") "rootViewController"))
                                 collect (xuk1-attribute e "destination"))
                         (remove nil (attributes "viewController" "storyboardIdentifier")))))
      (xi2-check "xuk2 scenes: outlets resolve and no id is used twice across the cases' scenes"
                 '(t t)
                 (lambda () (subseq (xuk1-document-checks document) 0 2)))
      (xi2-check "xuk2 back trigger -> back button: not drawn as a button, said so; the case without one hides its back button, the others do not"
                 '(nil ("back") ("YES"))
                 (lambda ()
                   (list (find "back" (runtime "bindAction") :test #'equal)
                         (loop for text in (xuk1-comments document)
                               for at = (search ": the back button" text)
                               when at collect (string-trim " " (subseq text 0 at)))
                         (remove nil (attributes "navigationItem" "hidesBackButton")))))
      (xi2-check "xuk2 input DOMActivate -> Return: its field's primaryActionTriggered invokes qActivate"
                 '("qActivate")
                 (lambda ()
                   (loop for e in elements
                         when (and (string= (nav:local-name e) "textField")
                                   (search "-q-" (or (xuk1-attribute e "id") "")))
                           append (loop for a in (xuk1-elements e)
                                        when (and (string= (nav:local-name a) "userDefinedRuntimeAttribute")
                                                  (equal (xuk1-attribute a "keyPath") "bindAction"))
                                          collect (xuk1-attribute a "value")))))
      (xi2-check "xuk2 label from the data -> title: the trigger's button takes goLabel, and no fixed title"
                 '(("goLabel") "")
                 (lambda ()
                   (loop for e in elements
                         when (and (string= (nav:local-name e) "button")
                                   (search "-go-" (or (xuk1-attribute e "id") "")))
                           return (list (loop for a in (xuk1-elements e)
                                              when (and (string= (nav:local-name a) "userDefinedRuntimeAttribute")
                                                        (equal (xuk1-attribute a "keyPath") "bindKeyPath"))
                                                collect (xuk1-attribute a "value"))
                                        (loop for a in (xuk1-elements e)
                                              when (string= (nav:local-name a) "state")
                                                return (xuk1-attribute a "title"))))))
      (xi2-check "xuk2 select1 of fixed items -> segmented control: its items' labels as segments, bound to kindIndex"
                 '(("Street" "Rural") ("kindIndex"))
                 (lambda ()
                   (loop for e in elements
                         when (string= (nav:local-name e) "segmentedControl")
                           return (list (loop for s in (xuk1-elements e)
                                              when (string= (nav:local-name s) "segment")
                                                collect (xuk1-attribute s "title"))
                                        (loop for a in (xuk1-elements e)
                                              when (and (string= (nav:local-name a) "userDefinedRuntimeAttribute")
                                                        (equal (xuk1-attribute a "keyPath") "bindKeyPath"))
                                                collect (xuk1-attribute a "value"))))))
      (xi2-check "xuk2 case label -> scene title: a labelled case's scene is titled by its label, the others by the form's title"
                 '("XUK2" "Second step" "XUK2")
                 (lambda () (remove nil (attributes "navigationItem" "title"))))
      (xi2-check "xuk2 rendering hints -> bindHint: the input's map-street and the trigger's map, not back's"
                 '("map" "map-street")
                 (lambda () (sort (runtime "bindHint") #'string<)))
      (host-check (xuk1-ibtool-absent)
                  "xuk2 live: ibtool compiles the navigation storyboard, no error or warning"
                  '(0 "") (lambda () (xuk1-ibtool storyboard))))))
