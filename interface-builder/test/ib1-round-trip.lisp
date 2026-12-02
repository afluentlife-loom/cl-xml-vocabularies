;;;; interface-builder/test/ib1-round-trip.lisp — IB1: Interface Builder
;;;; documents read into objects and written back.
;;;;
;;;; Self-verifying, over a corpus of storyboards and xibs (by default
;;;; selvedge's, beside this repository: selvedge/selvedge-studio/
;;;; xcode-storyboard, ninety-odd files from Xcode's templates, Apple's
;;;; samples, ibtool's own rewrites and selvedge's probes; IB_CORPUS names
;;;; another):
;;;;   every file reads;
;;;;   its content survives: read again from what was written, it is the same
;;;;     elements, attributes in the same order, comments and text;
;;;;   a file Interface Builder wrote is written back byte for byte;
;;;;   ibtool says of the written file what it says of the original (its exit
;;;;     status and its messages), macOS only.
;;;; And on a fixture of its own: the classes grow (a class per element, a
;;;; slot per attribute, a vocabulary per platform), an edit in Lisp changes
;;;; exactly its line, and an element made in Lisp is written as IB writes.

(defpackage #:cl-xml-vocabularies/interface-builder/test
  (:use #:cl #:cl-xml-vocabularies/interface-builder)
  (:export #:run))

(in-package #:cl-xml-vocabularies/interface-builder/test)

(defvar *results* '())

(defun check (name ok &optional detail)
  (push (and ok t) *results*)
  (format t "~&  ~:[x~;+~]  ~a~@[~%       ~a~]~%" ok name (unless ok detail))
  ok)

;;; ── The fixture ─────────────────────────────────────────────────────

(defparameter +fixture+
  (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<document type=\"com.apple.InterfaceBuilder3.CocoaTouch.Storyboard.XIB\" version=\"3.0\" toolsVersion=\"25098\" targetRuntime=\"iOS.CocoaTouch\" initialViewController=\"vc\">
    <scenes>
        <!--Booking-->
        <scene sceneID=\"sc\">
            <objects>
                <viewController id=\"vc\" sceneMemberID=\"viewController\">
                    <view key=\"view\" contentMode=\"scaleToFill\" id=\"v\">
                        <subviews>
                            <slider opaque=\"NO\" value=\"1\" minValue=\"1\" maxValue=\"14\" id=\"s\"/>
                            <label text=\"It's &quot;one&quot;&#10;night\" id=\"l\"/>
                        </subviews>
                    </view>
                </viewController>
            </objects>
        </scene>
    </scenes>
    <resources>
        <string key=\"note\">  two
lines &amp; &lt;more&gt; </string>
    </resources>
</document>
"))

(defun descendants (element name)
  (let ((found '()))
    (labels ((walk (e)
               (when (typep e 'ib-element)
                 (when (string= (element-name e) name) (push e found))
                 (mapc #'walk (element-children e)))))
      (walk element))
    (nreverse found)))

(defun check-fixture ()
  (let* ((document (read-ib-string +fixture+))
         (slider (first (descendants (document-root document) "slider")))
         (slider-class (class-name (class-of slider))))
    (check "the fixture is written back byte for byte" (string= (ib-string document) +fixture+)
           (ib-string document))
    (check "its platform is the root's type's: CocoaTouch" (equal (document-platform-of document) "cocoa-touch"))
    (check "a slider is an instance of the class slider in the CocoaTouch vocabulary, a slot per attribute"
           (and (eq (symbol-package slider-class) (platform-vocabulary "cocoa-touch"))
                (string= (symbol-name slider-class) "slider")
                (equal (mapcar #'symbol-name (class-attributes slider-class))
                       '("opaque" "value" "minValue" "maxValue" "id"))
                (equal (ib-attribute slider "maxValue") "14"))
           (class-attributes slider-class))
    (check "a Cocoa xib's slider is another class, in the Cocoa vocabulary"
           (let ((xib (read-ib-string (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<document type=\"com.apple.InterfaceBuilder3.Cocoa.XIB\"><slider id=\"x\"/></document>~%"))))
             (not (eq (class-of (first (descendants (document-root xib) "slider"))) (class-of slider)))))
    ;; An edit in Lisp: one attribute changed, one added; only that line moves.
    (setf (ib-attribute slider "maxValue") "21"
          (ib-attribute slider "continuous") "NO")
    (let ((before (uiop:split-string +fixture+ :separator '(#\Newline)))
          (after (uiop:split-string (ib-string document) :separator '(#\Newline))))
      (check "an edit in Lisp changes its element's line alone, the new attribute after the others"
             (and (= (length before) (length after))
                  (equal (loop for b in before for a in after unless (string= a b) collect a)
                         '("                            <slider opaque=\"NO\" value=\"1\" minValue=\"1\" maxValue=\"21\" id=\"s\" continuous=\"NO\"/>")))
             (ib-string document)))
    (check "the class grew a slot for it, and the slider made before has it"
           (and (member "continuous" (mapcar #'symbol-name (class-attributes slider-class)) :test #'string=)
                (equal (ib-attribute slider "continuous") "NO"))))
  (let ((made (make-ib-element "cocoa-touch" "stepper"
                               :attributes '(("minimumValue" . "1") ("maximumValue" . "14") ("id" . "st")))))
    (check "an element made in Lisp is written as IB writes one"
           (string= (ib-string (make-instance 'ib-document :platform "cocoa-touch" :root made))
                    (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<stepper minimumValue=\"1\" maximumValue=\"14\" id=\"st\"/>~%")))))

;;; ── The corpus ──────────────────────────────────────────────────────

(defun corpus-directory ()
  (let ((named (uiop:getenv "IB_CORPUS")))
    (if (and named (plusp (length named)))
        (uiop:ensure-directory-pathname named)
        ;; this system is in interface-builder/, inside the repository, which
        ;; is beside selvedge in local-projects
        (uiop:merge-pathnames* "../../selvedge/selvedge-studio/xcode-storyboard/"
                               (asdf:system-source-directory "cl-xml-vocabularies-interface-builder")))))

(defun corpus-files (directory)
  (sort (remove-if (lambda (p) (search "/build/" (namestring p)))
                   (append (directory (merge-pathnames "**/*.storyboard" directory))
                           (directory (merge-pathnames "**/*.xib" directory))))
        #'string< :key #'namestring))

(defun ib-written-p (text)
  "Was TEXT written by Interface Builder (or ibtool)? Its declaration as they
write it, no space before `/>`, no element starting on another's line (they
write one element a line, but for text), a final newline."
  (and (uiop:string-prefix-p (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%") text)
       (not (search " />" text))
       (not (search "><" text))
       (plusp (length text))
       (char= (char text (1- (length text))) #\Newline)))

(defun canonical (node)
  "NODE as a list to compare: an element's name, its attributes in order with
their packages, its children."
  (etypecase node
    (string (list :text node))
    (ib-comment (list :comment (comment-text node)))
    (ib-element (list* (element-name node)
                       (loop for (slot . value) in (element-attributes node)
                             collect (list (package-name (symbol-package slot)) (symbol-name slot) value))
                       (element-namespaces node)
                       (mapcar #'canonical (element-children node))))))

(defun first-difference (a b)
  (let ((as (uiop:split-string a :separator '(#\Newline)))
        (bs (uiop:split-string b :separator '(#\Newline))))
    (loop for x in as for y in bs for line from 1
          unless (string= x y) return (format nil "line ~d:~%         was ~s~%     written ~s" line x y)
          finally (return (format nil "lengths ~d and ~d lines" (length as) (length bs))))))

(defun ibtool-verdict (file directory)
  "What ibtool says compiling FILE into DIRECTORY: its exit status and its
messages, without the paths that differ between two copies."
  (let* ((out (merge-pathnames (make-pathname :name "out" :type (if (equal (pathname-type file) "xib") "nib" "storyboardc"))
                               directory))
         (result (multiple-value-list
                  (uiop:run-program (list "xcrun" "ibtool" "--errors" "--warnings" "--notices"
                                          "--output-format" "human-readable-text"
                                          "--compile" (uiop:native-namestring out) (uiop:native-namestring file))
                                    :output :string :error-output :string :ignore-error-status t))))
    (list (third result)
          (sort (remove-if (lambda (line) (or (zerop (length line)) (search "/* com.apple.ibtool" line)))
                           ;; without paths, and without the time and process
                           ;; ids ibtoold puts before what it logs
                           (mapcar (lambda (line)
                                     (cl-ppcre:regex-replace
                                      "^\\d{4}-\\d\\d-\\d\\d [\\d:.]+ ibtoold\\[\\d+:\\d+\\] "
                                      (cl-ppcre:regex-replace-all "/[^ :]*/" line "") ""))
                                   (uiop:split-string (concatenate 'string (first result) (second result))
                                                      :separator '(#\Newline))))
                #'string<))))

(defun ibtool-refuses-p (file)
  "Does ibtool refuse FILE with an error?"
  (let ((out (merge-pathnames (format nil "ib1-refuses-~36r.nib" (random (expt 36 6))) (uiop:temporary-directory))))
    (prog1 (search "com.apple.ibtool.errors"
                   (uiop:run-program (list "xcrun" "ibtool" "--errors" "--compile" (uiop:native-namestring out)
                                           (uiop:native-namestring file))
                                     :output :string :ignore-error-status t))
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname out) :validate t :if-does-not-exist :ignore)
      (uiop:delete-file-if-exists out))))

(defparameter +xpaths+
  '("count(//*)" "count(//@*)" "//comment()"
    "string-join(for $e in //* return name($e), ' ')"
    "string-join(//@id, ' ')" "string(/*/@type)" "count(//*[not(*)])"
    "//string/string()" "(//*)[last()]/@*"
    "string-join(//*[@key = 'view'][1]/ancestor::*/name(), '/')"
    "count(//*[@id][following-sibling::*])" "count(//connections/*)"
    "string-join(//*[@customClass]/@customClass, ',')"
    "count(//*[@id = //@destination])" "count(//*[@id] intersect //*[*])"
    "string-join(//*[@id][1]/following::*[position() le 3]/name(), ',')")
  "XPaths asked of a file and of its objects. None looks at the whitespace
that only formats the file, which the objects do not keep.")

(defun xpath-answer (expression context)
  "EXPRESSION's answer over CONTEXT, comparable across trees: each node as
its kind, its name and (but for an element or document, whose text includes
formatting) its string value."
  (let ((result (handler-case
                    (cl-xml-vocabularies/eval:evaluate-xpath
                     (coerce expression '(simple-array character (*)))
                     :environment (cl-xml-vocabularies/eval:make-environment :context-item context))
                  (error (e) (list :error (princ-to-string e))))))
    (mapcar (lambda (item)
              (if (cl-xml-vocabularies/dom:node-p item)
                  (list (cl-xml-vocabularies/dom:node-type item)
                        (cl-xml-vocabularies/dom:qualified-name item)
                        (unless (member (cl-xml-vocabularies/dom:node-type item) '(:element :document))
                          (cl-xml-vocabularies/dom:string-value item)))
                  (princ-to-string item)))
            (if (listp result) result (list result)))))

(defun xpath-differences (text document)
  "The XPaths of +XPATHS+ that answer differently over TEXT parsed and over
DOCUMENT's objects."
  (let ((parsed (cl-xml-vocabularies/dom:parse-xml text))
        (objects (cl-xml-vocabularies/object-xml:object-document document)))
    (loop for expression in +xpaths+
          for over-file = (xpath-answer expression parsed)
          for over-objects = (xpath-answer expression objects)
          unless (equal over-file over-objects)
            collect (format nil "~a~%         file ~s~%      objects ~s" expression
                            (subseq over-file 0 (min 3 (length over-file)))
                            (subseq over-objects 0 (min 3 (length over-objects)))))))

(defun check-corpus (&key (ibtool (uiop:os-macosx-p)))
  (let* ((directory (corpus-directory))
         (files (corpus-files directory))
         (unread '()) (refused-alike '()) (changed '()) (asked-otherwise '()) (unfaithful '()) (ib-written 0) (judged-otherwise '())
         (scratch (uiop:ensure-directory-pathname
                   (merge-pathnames (format nil "ib1-~36r/" (random (expt 36 6))) (uiop:temporary-directory)))))
    (unless files
      (format t "~&  IB1 corpus: no storyboards or xibs under ~a; set IB_CORPUS~%" directory)
      (return-from check-corpus))
    (dolist (file files)
      (let* ((text (uiop:read-file-string file :external-format :utf-8))
             (document (handler-case (read-ib-string text :pathname file)
                         (error (e)
                           ;; Refused as ibtool refuses it (a probe that is not
                           ;; XML with namespaces, say), it is read as IB reads it.
                           (if (and ibtool (ibtool-refuses-p file))
                               (push (enough-namestring file directory) refused-alike)
                               (push (format nil "~a: ~a" (enough-namestring file directory) e) unread))
                           nil))))
        (when document
          (let ((written (ib-string document)))
            (let ((differences (xpath-differences text document)))
              (when differences
                (push (format nil "~a: ~{~a~^~%       ~}" (enough-namestring file directory) differences)
                      asked-otherwise)))
            (unless (equal (canonical (document-root document))
                           (canonical (document-root (read-ib-string written :pathname file))))
              (push (enough-namestring file directory) changed))
            (when (ib-written-p text)
              (incf ib-written)
              (unless (string= text written)
                (push (format nil "~a: ~a" (enough-namestring file directory) (first-difference text written))
                      unfaithful)))
            (when ibtool
              (let ((original-dir (merge-pathnames "a/" scratch))
                    (written-dir (merge-pathnames "b/" scratch)))
                (ensure-directories-exist original-dir)
                (ensure-directories-exist written-dir)
                (let ((original (merge-pathnames (file-namestring file) original-dir))
                      (copy (merge-pathnames (file-namestring file) written-dir)))
                  (with-open-file (out original :direction :output :if-exists :supersede :external-format :utf-8)
                    (write-string text out))
                  (write-ib-file document copy)
                  (unless (equal (ibtool-verdict original original-dir) (ibtool-verdict copy written-dir))
                    (push (format nil "~a: ~s~%       written: ~s" (enough-namestring file directory)
                                  (ibtool-verdict original original-dir) (ibtool-verdict copy written-dir))
                          judged-otherwise))
                  (uiop:delete-directory-tree original-dir :validate t :if-does-not-exist :ignore)
                  (uiop:delete-directory-tree written-dir :validate t :if-does-not-exist :ignore))))))))
    (format t "~&  IB1 corpus: ~d files under ~a, ~d written by Interface Builder~%"
            (length files) directory ib-written)
    (check (format nil "every file reads (~d), or is refused as ibtool refuses it (~d~@[: ~{~a~^, ~}~])"
                   (length files) (length refused-alike) refused-alike)
           (null unread) (format nil "~{~a~^~%       ~}" unread))
    (check (format nil "XPath over every file's objects answers as over the file (~d XPaths each)"
                   (length +xpaths+))
           (null asked-otherwise) (format nil "~{~a~^~%       ~}" (reverse asked-otherwise)))
    (check "every file's content survives being written and read again" (null changed)
           (format nil "~{~a~^~%       ~}" changed))
    (check (format nil "every file Interface Builder wrote is written back byte for byte (~d)" ib-written)
           (null unfaithful) (format nil "~{~a~^~%       ~}" (reverse unfaithful)))
    (when ibtool
      (check "ibtool says of every written file what it says of the original" (null judged-otherwise)
             (format nil "~{~a~^~%       ~}" (reverse judged-otherwise))))
    (format t "~&  classes grown: ~{~a~^, ~}~%"
            (loop for platform in '("cocoa" "cocoa-touch" "apple-tv" "watch-kit")
                  collect (format nil "~a ~d" platform (length (vocabulary-classes platform)))))))

(defun run (&key (ibtool (uiop:os-macosx-p)))
  "IB1. Return the number passed and the number failed."
  (setf *results* '())
  (check-fixture)
  (check-corpus :ibtool ibtool)
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
