;;;; fn-option.lisp — F&O 4.0's xinclude option: a second FACADE over the core.
;;;;
;;;; spec:fn-40#func-doc “fn:doc” and spec:fn-40#func-parse-xml
;;;; “fn:parse-xml” take an option `xinclude': `Any xi:include elements are
;;;; expanded.' The expansion is XInclude 1.0 (Second Edition)'s, so it is
;;;; the specification's processor of core.lisp — and only ONE step is
;;;; different, because only one thing is: who is asking. RESOLVE
;;;; (resolver.lisp) is called by a host, and reads any file an xi:include
;;;; names (decision of 2026-11-10, internal record of 2026-11-09: XInclude stays host-invoked). This
;;;; facade is called by a stylesheet or a query, through the fn: doors, so
;;;; its ACQUIRE asks the trust every fn: door asks before anything is
;;;; fetched (FN-OPTION-PROCESSOR). A policy, a subclass with a method on
;;;; one step — never a fork of the spec path (internal record of 2026-11-25, decision of 2026-11-25).
;;;;
;;;; fn cannot call this system (it depends on fn's shared resolver), so fn
;;;; declares a hook, FN::*XINCLUDE-HOOK*, and this file installs it at
;;;; load: an image with /xinclude has an XInclude processor, and
;;;; fn:system-properties' supports-xinclude says so (internal record of 2026-11-26, decision
;;;; 894).

(in-package #:cl-xml-vocabularies/xinclude)

(defclass fn-option-processor (xinclude-processor)
  ((function :initarg :function :initform "fn:doc" :reader processor-function
             :documentation "The fn: door that asked, named in its refusals."))
  (:documentation
   "The XInclude processor behind F&O 4.0's xinclude option: XInclude 1.0
    (Second Edition) exactly as XINCLUDE-PROCESSOR answers it, every
    acquisition held to the trust of the code that called the door (its
    ACQUIRE :AROUND)."))

(defmethod acquire :around ((processor fn-option-processor) include)
  "INCLUDE's resource, once the trust of the calling code admits it, asked
   BEFORE anything is probed or read. Two cells, the two every fn: door
   asks:
   - DOM:*TRUST-EXTERNAL*, the trust-external option as the door's
     %WITH-EXTERNAL-TRUST bound it (the request AND the trust in force).
     F&O 4.0's trust-external `Indicates whether processing the document
     may cause other external resources to be fetched (including … documents
     referenced using … XInclude elements)', default false; refused, it is
     DOM:EXTERNAL-RESOURCE-UNTRUSTED, which the door raises as err:FODC0016
     (fn:doc-available answers false).
   - DOM:*TRUST-LOCAL-FILES*, the read cell, for a file
     (FN::REFUSE-UNTRUSTED-FILE: err:FODC0016 outside a host's directory).
     A remote href is the shared resolver's, whose own trust holds.
   Neither refusal is an XINCLUDE-RESOURCE-ERROR, so no xi:fallback hides
   it. Untrusted nested code (DOM:CALL-WITH-NESTED-CODE-TRUST NIL) has both
   cells NIL: it reads no file an xi:include names."
  (let ((href (include-href include)))
    (unless cl-xml-vocabularies/dom:*trust-external*
      (error 'cl-xml-vocabularies/dom:external-resource-untrusted
             :what "XInclude resource" :path (or href (include-base include) "")))
    (unless (remote-href-p href)
      (cl-xml-vocabularies/fn::refuse-untrusted-file
       (resolve-href-relative-to href (include-base include))
       (processor-function processor)))
    (call-next-method)))

(defun fn-option-base (base)
  "BASE, a base URI as an fn: door holds it — a pathname, a file: URI, a
   path, another URI, or NIL — as the core resolves hrefs against it: a
   file's path as a namestring, anything else as it is (the core merges a
   remote document's relative hrefs as pathnames, internal record of 2026-11-25's F4)."
  (cond ((pathnamep base) (namestring base))
        ((not (and (stringp base) (plusp (length base)))) nil)
        ((and (>= (length base) 5) (string-equal "file:" base :end2 5))
         (namestring (cl-xml-vocabularies/fn::parse-file-uri base)))
        (t base)))

(defun expand-for-fn-option (document base-uri function)
  "DOCUMENT with its xi:include elements expanded for F&O 4.0's xinclude
   option (spec:fn-40#func-doc “fn:doc”, spec:fn-40#func-parse-xml
   “fn:parse-xml”), by an FN-OPTION-PROCESSOR: a NEW piece document, the
   core's PROCESS-DOCUMENT, its hrefs resolved against BASE-URI
   (FN-OPTION-BASE), carrying DOCUMENT's own base URI. FUNCTION names the
   door. What FN::*XINCLUDE-HOOK* calls.

   An XInclude error — a missing resource with no xi:fallback, an
   inclusion loop, a parse value or pointer this processor refuses — is
   err:FODC0002 naming FUNCTION: F&O 4.0 names no code for it, and
   FODC0002 is the one fn:doc gives a resource it cannot retrieve or parse.
   A trust refusal (ACQUIRE :AROUND) is not an XInclude error, and reaches
   the door as itself."
  (let ((result (handler-case
                    (process-document (make-instance 'fn-option-processor :function function)
                                      document :base-uri (fn-option-base base-uri))
                  (xinclude-error (c)
                    (error "err:FODC0002 — ~a: XInclude: ~a" function c))))
        (own (dom:base-uri document)))
    (when own
      (setf (dom:base-uri result) own))
    result))

;;; Installed at load: with this system, the image has an XInclude processor.
(setf cl-xml-vocabularies/fn::*xinclude-hook* 'expand-for-fn-option)
