;;;; htmx-rewrite.lisp — xi:include → htmx-stub transform.
;;;;
;;;; Instead of resolving xi:include in place (which yields a fully-
;;;; composed document, one HTTP response), this transform emits an
;;;; htmx-driven async-load stub:
;;;;
;;;;   <xi:include href="units.xhtml" xpointer="C1"/>
;;;;     ↓
;;;;   <div hx-get="/fragment?doc=units.xhtml&xpointer=C1"
;;;;        hx-trigger="load"
;;;;        hx-swap="outerHTML"
;;;;        class="xinclude-stub">
;;;;     [fallback content, if any, OR a "Loading…" indicator]
;;;;   </div>
;;;;
;;;; A POLICY over the XInclude core (core.lisp; internal record of 2026-11-25, decision of 2026-11-25):
;;;; HTMX-STUB-PROCESSOR replaces PROCESS-INCLUDE and nothing else, so the
;;;; walk, the copy and the NEW result document are the core's, as the
;;;; facade's are. Until internal record of 2026-11-25 it mutated an fxml tree in place.
;;;;
;;;; Trade-offs vs inline composition (handled by xinclude:resolve):
;;;;
;;;;   - Browser receives a small skeleton; each fragment loads in
;;;;     parallel after page parse → faster time-to-first-paint
;;;;     when there are many fragments.
;;;;
;;;;   - Each fragment is independently cacheable.
;;;;
;;;;   - Requires htmx (or a similar JS client). For JS-less /
;;;;     crawler / archival uses, prefer xinclude:resolve.
;;;;
;;;;   - xi:fallback content makes a sensible visible placeholder —
;;;;     the user sees something while the fragment loads. When no
;;;;     fallback is provided, a default "Loading…" indicator is
;;;;     emitted (overridable via *default-stub-content*).

(in-package #:cl-xml-vocabularies/xinclude)

(defparameter *fragment-endpoint-path* "/fragment"
  "URL path for the fragment endpoint that serves htmx-stub GETs.
   The rewrite emits hx-get URLs as `${path}?doc=…&xpointer=…`.")

(defparameter *htmx-stub-class* "xinclude-stub"
  "CSS class on the emitted <div> stub. Useful for styling the
   loading state.")

(defparameter *default-stub-content* "Loading…"
  "Default text shown inside the stub while htmx fetches the
   fragment. Used only when the xi:include has no xi:fallback child.")

(defparameter *htmx-trigger* "load"
  "hx-trigger value on the stub. Default 'load' fires on DOM ready;
   use 'revealed' for lazy-load (fragment fetched only when scrolled
   into view).")

(defparameter *htmx-update-event* "xinclude-changed"
  "The event a live stub asks its fragment again at (REWRITE-TO-HTMX :UPDATES
   :REFETCH), raised on the stub by the page's script when the change stream
   names it (src/web/live-includes.js, which spells it the same).")

(defun url-encode (s)
  "Percent-encode S for use in a URL query value. RFC 3986 unreserved
   characters pass through; everything else is %XX-encoded."
  (with-output-to-string (out)
    (loop for c across s do
      (cond
        ((or (alphanumericp c)
             (member c '(#\- #\_ #\. #\~) :test #'char=))
         (write-char c out))
        (t
         (let ((octets (babel:string-to-octets (string c) :encoding :utf-8)))
           (loop for o across octets do
             (format out "%~2,'0X" o))))))))

(defun build-fragment-url (href xpointer)
  "Build the hx-get URL for a stub. Per the endpoint convention:
   `${path}?doc=<encoded-href>&xpointer=<encoded-xpointer>`. When
   XPOINTER is NIL, omit the parameter (endpoint default behaviour
   returns the whole document)."
  (let ((parts (list (format nil "doc=~A" (url-encode href)))))
    (when xpointer
      (push (format nil "xpointer=~A" (url-encode xpointer)) parts))
    (format nil "~A?~{~A~^&~}" *fragment-endpoint-path* (nreverse parts))))

(defparameter +xhtml-namespace-uri+ "http://www.w3.org/1999/xhtml")

(defun include-address (include)
  "(values HREF POINTER) of INCLUDE, an xi:include: what its stub asks the
   fragment endpoint for, POINTER NIL for the whole document. Its fragid, and
   its parse, are not asked for."
  (values (element-attribute include "href") (element-attribute include "xpointer")))

(defun stub-attributes (href xpointer updates)
  "(NAME . VALUE) of each attribute of the stub of HREF and XPOINTER. UPDATES is
   REWRITE-TO-HTMX's. A live stub says its address as the include writes it,
   which is how an event names it, and STAYS when its fragment arrives
   (innerHTML, where a stub that is done is replaced), or there would be nothing
   to tell; asked again while a request is under way it leaves that one for the
   new (hx-sync), whose answer is later."
  (let ((address `(("data-xi-doc" . ,href) ,@(and xpointer `(("data-xi-pointer" . ,xpointer))))))
    (ecase updates
      ((nil) `(("hx-get" . ,(build-fragment-url href xpointer))
               ("hx-trigger" . ,*htmx-trigger*)
               ("hx-swap" . "outerHTML")
               ("class" . ,*htmx-stub-class*)))
      (:refetch `(("hx-get" . ,(build-fragment-url href xpointer))
                  ("hx-trigger" . ,(format nil "~a, ~a" *htmx-trigger* *htmx-update-event*))
                  ("hx-swap" . "innerHTML")
                  ("hx-sync" . "this:replace")
                  ("class" . ,*htmx-stub-class*)
                  ,@address))
      (:apply `(("class" . ,*htmx-stub-class*) ,@address)))))

(defun build-htmx-stub (builder href xpointer fallback-children &optional updates)
  "Build the replacement <div> for an xi:include into BUILDER.
   FALLBACK-CHILDREN is a list of nodes to copy into the stub body
   (from the xi:include's xi:fallback child, when present); UPDATES is
   REWRITE-TO-HTMX's.

   The XHTML default namespace is DECLARED, not only implied by the
   element's name: fxml's serialiser emitted only declarations that
   existed as attribute nodes, and a stub built without one went out as a
   bare `<div>' in no namespace. The engine's builder keeps the copied
   fallback content in its own namespace under that default — a
   no-namespace <oops> is written with xmlns=\"\", where under fxml it was
   written bare and so re-read as XHTML (internal record of 2026-11-25 K5)."
  (dom:pb-start-element builder nil "div" +xhtml-namespace-uri+)
  (dom:pb-declare-namespace builder "" +xhtml-namespace-uri+)
  (loop for (name . value) in (stub-attributes href xpointer updates)
        do (dom:pb-add-attribute builder nil name "" value))
  (if fallback-children
      (dolist (child fallback-children)
        (dom:pb-append-copy builder child))
      (dom:pb-append-text builder *default-stub-content*))
  (dom:pb-end-element builder))

(defclass htmx-stub-processor (xinclude-processor)
  ((updates :initarg :updates :initform nil :reader processor-updates
            :documentation "REWRITE-TO-HTMX's UPDATES."))
  (:documentation
   "A policy over the XInclude core that resolves nothing: each xi:include
    becomes an htmx stub (BUILD-HTMX-STUB) that fetches its fragment after
    page load. Only PROCESS-INCLUDE is replaced; the walk, the copy and
    the result are the core's."))

(defmethod process-include ((processor htmx-stub-processor) builder node base chain)
  (declare (ignore base chain))
  (let ((fallback (find-fallback-child node)))
    (multiple-value-bind (href xpointer) (include-address node)
      (build-htmx-stub builder href xpointer
                       (and fallback (dom:child-nodes fallback))
                       (processor-updates processor)))))

(defun rewrite-to-htmx (document &key updates)
  "DOCUMENT with each xi:include replaced by an htmx stub <div>, as a NEW
   piece document (HTMX-STUB-PROCESSOR over the core); DOCUMENT is
   untouched. xi:fallback content becomes the visible placeholder; the
   default `Loading…' is used when no fallback exists.

   UPDATES makes the stubs live, told of changes by the change stream
   (src/web/change-stream.lisp, internal record of 2026-12-04): :REFETCH, an htmx stub that asks
   for its fragment again at *HTMX-UPDATE-EVENT*; :APPLY, a stub with no
   htmx, its fragment fetched and edited in place by the page's script
   (src/web/live-includes.js)."
  (process-document (make-instance 'htmx-stub-processor :updates updates) document))

(defun rewrite-to-htmx-file (input-path &key output-path)
  "Convenience: parse INPUT-PATH, run REWRITE-TO-HTMX, write to
   OUTPUT-PATH (or return the rewritten document when OUTPUT-PATH
   is NIL)."
  (let ((rewritten (rewrite-to-htmx (parse-document input-path))))
    (cond
      (output-path (serialize-to-file rewritten output-path))
      (t rewritten))))
