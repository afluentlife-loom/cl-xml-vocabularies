;;;; resolver.lisp — XInclude 1.0 (Second Edition), eager: the FACADE.
;;;;
;;;; XML Inclusions (XInclude) Version 1.0 (Second Edition) resolves every
;;;; xi:include of a document, recursively, into a result infoset. That is
;;;; the specification's processor — XINCLUDE-PROCESSOR, whose methods are
;;;; the steps of core.lisp — made and run over one document. Nothing here
;;;; decides anything the core does not; a caller that wants another policy
;;;; drives the core directly (PROCESS-DOCUMENT with its own processor) and
;;;; these answers stay as they are.
;;;;
;;;; ── History, kept because it is what the label's cases were measured on
;;;;
;;;; This file was an STP program until 3d4a336 (2026-08-18) took cxml-stp
;;;; out of the default graph, then (ported 2026-08-30) an fxml program: it
;;;; parsed with fxml, mutated the host in place and serialised with fxml's
;;;; sink. Plan-0541 (decision of 2026-11-25) moved it onto the engine's own reader
;;;; and documents: the facade's answer is a NEW piece document, the
;;;; source untouched, and every xinclude-conformance case answers the
;;;; verdict and the bytes it answered before (internal record docs/investigations/
;;;; internal record of 2026-11-25).

(in-package #:cl-xml-vocabularies/xinclude)

(defun parse-document (path)
  "PATH read by the engine's own reader (the scaffold reader) into a
   document that carries its base URI."
  (dom:parse-file-with-base-uri path))

(defun resolve (document &key base-uri)
  "XInclude 1.0's result infoset for DOCUMENT: every xi:include resolved,
   recursively, by the specification's processor (XINCLUDE-PROCESSOR) —
   a NEW piece document; DOCUMENT, an engine document or element, is
   untouched (XInclude 1.0 §4.5: the result is `a copy of the source
   infoset'). It was mutated in place until internal record of 2026-11-25.

   BASE-URI is the base DOCUMENT's hrefs resolve against; by default
   DOCUMENT's own (PARSE-DOCUMENT records it)."
  (process-document (make-instance 'xinclude-processor) document :base-uri base-uri))

(defun serialize-to-string (document)
  "DOCUMENT as XML text, through the engine's own serialiser."
  (dom:piece-to-xml-string document))

(defun serialize-to-file (document output-path)
  "Write DOCUMENT to OUTPUT-PATH as UTF-8 XML, through the engine's own
   serialiser (fxml's octet sink until internal record of 2026-11-25)."
  (with-open-file (s output-path :direction :output
                                 :if-exists :supersede
                                 :if-does-not-exist :create
                                 :element-type '(unsigned-byte 8))
    (write-sequence (dom:piece-to-xml-octets document) s)))

(defun resolve-file (input-path &key output-path)
  "Convenience: parse INPUT-PATH, RESOLVE it, and write the result to
   OUTPUT-PATH (or return the resolved document when OUTPUT-PATH is NIL)."
  (let ((resolved (resolve (parse-document input-path) :base-uri input-path)))
    (cond
      (output-path (serialize-to-file resolved output-path))
      (t resolved))))
