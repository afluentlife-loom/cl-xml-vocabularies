;;;; xforms/test/xf16-feed-edit-sets.lisp — XF16 (internal record of 2026-12-06, decision of 2026-12-05): the
;;;; form's change feed is a view of the edit set it writes in. A batch closed
;;;; inside an open set (DOM::WITH-EDIT-SET; the web change log's COMMIT-CHANGES
;;;; is one) is held until the outermost set commits, then published in order;
;;;; one the set rolls back is dropped, and the feed's revision is as before it.
;;;; Outside a set nothing changed: a fatal error's batch is still published at
;;;; the signal (decisions of 2026-11-15 and 2026-11-16). Until internal record of 2026-12-06 the feed delivered what
;;;; the change log then undid: internal record of 2026-12-05's failed-set cell, F1 and F2 here.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xf16-form+
  "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:d='urn:d'><h:head><xf:model id='m'><xf:instance><d:r/></xf:instance></xf:model></h:head><h:body><xf:input ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>go</xf:label><xf:action ev:event='DOMActivate'><xf:setvalue ref='d:a'>two</xf:setvalue><xf:dispatch name='xforms-compute-exception' targetid='m'/></xf:action></xf:trigger><xf:trigger><xf:label>write</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>three</xf:setvalue></xf:trigger><xf:trigger><xf:label>four</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>four</xf:setvalue></xf:trigger><xf:trigger><xf:label>fail</xf:label><xf:dispatch ev:event='DOMActivate' name='xforms-compute-exception' targetid='m'/></xf:trigger></h:body></h:html>"
  "internal record of 2026-12-05's cell's form: `go' writes d:a then raises a fatal error in one
   action; `write' and `four' write; `fail' raises the fatal error alone.")

(defparameter +xf16-instance+ "<d:r xmlns:d='urn:d'><d:a>one</d:a></d:r>")

(defun xf16-form-over (document delivered &optional file)
  "A form over DOCUMENT whose feed pushes (REVISION VALUES FILE-TEXT) on
   DELIVERED, a cons, for each batch it delivers; FILE-TEXT FILE's text then."
  (let ((fm (xf:make-form-model (nav:parse-xml +xf16-form+) :instance-documents (list (cons nil document)))))
    (xf:form-model-subscribe fm :function
                             (lambda (b)
                               (push (list (getf b :revision)
                                           (mapcar (lambda (pair) (nav:string-value (cdr pair))) (getf b :values))
                                           (and file (uiop:read-file-string file)))
                                     (car delivered))))
    fm))

(defun xf16-logged (labels)
  "LABELS activated inside one WEB:COMMIT-CHANGES of a file holding
   +XF16-INSTANCE+: (ENDED DELIVERED FEED-REVISION FILE-TEXT), DELIVERED
   oldest first, ENDED :FATAL or the commit's revision."
  (load-without-reload "cl-xml-vocabularies-contrib/web")
  (flet ((web (name &rest arguments) (apply (find-symbol name "CL-XML-VOCABULARIES/WEB") arguments)))
    (let* ((directory (uiop:ensure-directory-pathname
                       (merge-pathnames (format nil "xf16-~36r/" (random (expt 36 8) (make-random-state t)))
                                        (uiop:temporary-directory))))
           (path (merge-pathnames "u.xml" directory))
           (delivered (list '())) (fm nil))
      (ensure-directories-exist directory)
      (unwind-protect
           (progn
             (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
               (write-string +xf16-instance+ out))
             (let* ((log (web "OPEN-CHANGE-LOG" :root directory))
                    (ended (handler-case
                               (web "COMMIT-CHANGES" log "u.xml"
                                    (lambda (document edit)
                                      (declare (ignore edit))
                                      (setf fm (xf16-form-over document delivered path))
                                      (dolist (label labels) (xf:form-model-activate fm :label label))))
                             (xf:xforms-fatal () :fatal))))
               (list ended (reverse (car delivered)) (xf::form-model-revision fm)
                     (uiop:read-file-string path))))
        (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))))

(defun xf16-bare (how)
  "A form over a document no change log holds, written in a bare edit set as
   HOW says, then once more outside any set: (DELIVERED FEED-REVISION
   DELIVERED-AFTER), each delivered list oldest first."
  (let* ((document (nav:pd-from-scaffold (nav:parse-xml +xf16-instance+)))
         (delivered (list '()))
         (fm (xf16-form-over document delivered))
         (pd (nav::pn-document document)))
    (ecase how
      (:nested (nav::with-edit-set (:documents (list pd))
                 (xf:form-model-activate fm :label "write")
                 (handler-case (nav::with-edit-set ()
                                 (xf:form-model-activate fm :label "four")
                                 (error "xf16 inner"))
                   (simple-error () nil))))
      (:throw (catch 'xf16-out
                (nav::with-edit-set (:documents (list pd))
                  (xf:form-model-activate fm :label "write")
                  (throw 'xf16-out nil))))
      (:outside (handler-case (xf:form-model-activate fm :label "go")
                  (xf:xforms-fatal () nil))))
    (let ((before (reverse (car delivered)))
          (revision (xf::form-model-revision fm)))
      (setf (car delivered) '())
      (unless (eq how :outside) (xf:form-model-activate fm :label "four"))
      (list before revision (reverse (car delivered))))))

(defun test-xquery-reader-xf16-feed-edit-sets ()
  "XF16 (internal record of 2026-12-06, decision of 2026-12-05)."
  (format t "~%--- XF16: the form's feed a view of the edit set it writes in ---~%")
  (let ((one "<d:r xmlns:d='urn:d'><d:a>one</d:a></d:r>"))
    (check "xf16 F1 a write and a fatal error in one action inside a change log's set: no batch delivered, the feed at revision 0"
           (list :fatal '() 0 one) (xf16-logged '("go")) :test #'equal)
    (check "xf16 F2 a write, then a fatal error, two operations inside the set: no batch delivered"
           (list :fatal '() 0 one) (xf16-logged '("write" "fail")) :test #'equal)
    ;; a batch's :VALUES are nodes, read when delivered: both read the
    ;; committed value, the state the model has once the set is done
    (check "xf16 F3 a committed set: its batches delivered in order, once the file is written, its nodes read as committed"
           (list 1 '((1 ("four") "<d:r xmlns:d=\"urn:d\"><d:a>four</d:a></d:r>")
                     (2 ("four") "<d:r xmlns:d=\"urn:d\"><d:a>four</d:a></d:r>"))
                 2 "<d:r xmlns:d=\"urn:d\"><d:a>four</d:a></d:r>")
           (xf16-logged '("write" "four")) :test #'equal))
  (check "xf16 F4 a savepoint rolled back inside a committed set: its batch dropped, the outer's delivered"
         '(((1 ("three") nil)) 1 ((2 ("four") nil))) (xf16-bare :nested) :test #'equal)
  (check "xf16 F5 a THROW out of a set: no batch, the next one revision 1"
         '(() 0 ((1 ("four") nil))) (xf16-bare :throw) :test #'equal)
  (check "xf16 F6 outside any set a fatal error's batch is delivered at the signal (decisions of 2026-11-15, 2026-11-16)"
         '(((1 ("two") nil)) 1 ()) (xf16-bare :outside) :test #'equal))
