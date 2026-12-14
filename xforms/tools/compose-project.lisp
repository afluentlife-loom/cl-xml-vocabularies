;;;; xforms/tools/compose-project.lisp — an Android project for one form
;;;; (internal record of 2026-10-26 C3, 2026-10-26): xforms/android/ copied, and the Kotlin
;;;; compose.xsl writes for the form put into it.
;;;;
;;;;   (load "xforms/tools/compose-project.lisp")
;;;;   (compose-project:write-project "xforms/data/address.xhtml" "/tmp/address-app/"
;;;;                                  :remote-name "address" :view-name "AddressForm"
;;;;                                  :title "Address")
;;;;
;;;; Then, in the project, with the JDK Android Studio ships and a Gradle:
;;;;   gradle assembleDebug   ;  adb install -r app/build/outputs/apk/debug/app-debug.apk
;;;;
;;;; The project names no form of its own: Form.kt, written here, is the one
;;;; file that does — the view compose.xsl wrote and the name the form is
;;;; served under. local.properties names this machine's SDK.

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "../../tools/load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-xml-vocabularies-xforms")

(defpackage #:compose-project
  (:use #:cl)
  (:local-nicknames (#:xf #:cl-xml-vocabularies-xforms)
                    (#:dom #:cl-xml-vocabularies/dom))
  (:export #:write-project))

(in-package #:compose-project)

(defun template-directory ()
  "xforms/android/, the project every form's app is made from."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "android/"))

(defun put (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out))
  path)

(defun copy-template (into)
  "Every file of the template under INTO, at the same relative path."
  (let ((from (template-directory)))
    (dolist (file (directory (merge-pathnames "**/*.*" from)))
      (unless (uiop:directory-pathname-p file)
        (put (merge-pathnames (enough-namestring file from) into)
             (uiop:read-file-string file :external-format :utf-8))))))

(defun write-project (form-path into &key (remote-name "form") (view-name "FormView") (title "")
                                          (sdk (merge-pathnames "Library/Android/sdk/" (user-homedir-pathname))))
  "The Android project for the XForms document at FORM-PATH, written under
   INTO (a directory): the template, the runtime and the view compose.xsl
   writes for the form (served as REMOTE-NAME, its composable VIEW-NAME, its
   screen titled TITLE), Form.kt naming them, and local.properties naming
   SDK. Returns INTO."
  (let* ((into (uiop:ensure-directory-pathname into))
         (ir (xf:compile-form (dom:parse-xml (coerce (uiop:read-file-string form-path :external-format :utf-8)
                                                     '(simple-array character (*))))))
         (generated (merge-pathnames "app/src/main/kotlin/xforms/generated/" into)))
    (copy-template into)
    (put (merge-pathnames "FormRuntime.kt" generated)
         (xf:emit-compose ir :part :runtime))
    (put (merge-pathnames (format nil "~a.kt" view-name) generated)
         (xf:emit-compose ir :view-name view-name :remote-name remote-name :title title))
    (put (merge-pathnames "app/src/main/kotlin/xforms/app/Form.kt" into)
         (format nil "// Written by xforms/tools/compose-project.lisp: the form this app shows.~%package xforms.app~%~%import androidx.compose.runtime.Composable~%import xforms.generated.FormStore~%~%const val REMOTE_NAME = xforms.generated.~aRemoteName~%~%@Composable~%fun Form(store: FormStore) = xforms.generated.~a(store)~%"
                 view-name view-name))
    (put (merge-pathnames "local.properties" into)
         (format nil "sdk.dir=~a~%" (string-right-trim "/" (namestring sdk))))
    into))
