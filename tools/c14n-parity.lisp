;;;; c14n-parity.lisp — two guards on canonicalisation, over the W3C tree.
;;;;
;;;; GUARD 1, PARITY. A checksum cannot catch a canonicaliser that
;;;; drops or invents attributes: the output stays well-formed and
;;;; plausible. Worse for a differential, two implementations sharing
;;;; the same omission agree with each other — which is exactly the
;;;; failure mode of a pair written by one author. So each document's
;;;; SOURCE census is compared with what the SINK emitted: element,
;;;; attribute and PI counts must match. That compares the sink against
;;;; the DOCUMENT, not against another sink.
;;;;
;;;; GUARD 2, CROSS-IMPLEMENTATION. The SAME piece document is
;;;; canonicalised twice by code that shares nothing: through the
;;;; event-driven sink (canonical.lisp) and through the tree-driven
;;;; walker (piece-xml.lisp). Byte-identical output is required.
;;;;
;;;; Both start from PIECES deliberately. Driving one from STP instead
;;;; compared two REPRESENTATIONS, not two implementations: STP does
;;;; not keep an in-scope-but-unused default namespace declaration
;;;; (copy-49.xml in this corpus) where the scaffold does, so the two
;;;; disagreed while both were right about the tree handed to them.
;;;;
;;;; Between them the two guards separate "the canonicaliser is wrong"
;;;; from "the two implementations disagree", which are different
;;;; failures and were conflated before this existed.
;;;;
;;;; Namespace declarations are counted but NOT compared: a declaration
;;;; is not an attribute in either model, and C14N drops superfluous
;;;; ones by design.
;;;;
;;;; Refusals are tallied, not failed — the corpus contains documents
;;;; the scaffold declines by design (DTD-defined entities, non-UTF-8),
;;;; the same convention scaffold-differential uses.

(unless (find-package "CL-XML-VOCABULARIES/DOM")
  (asdf:load-system "cl-xml-vocabularies/dom"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; CORPUS-CACHE:CORPUS-ROOT below must be readable: this file is LOADed,
;; not a component of a system that could declare the dependency.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(defpackage #:c14n-parity
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export #:check))

(in-package #:c14n-parity)

(defun xml-files (&key (limit nil) (stride 1))
  (let* ((root (corpus-cache:corpus-root :xslt30-test))
         (files (directory (merge-pathnames "**/*.xml" root)))
         (strided (if (> stride 1)
                      (loop for f in files for k from 0
                            when (zerop (mod k stride)) collect f)
                      files)))
    (if limit (subseq strided 0 (min limit (length strided))) strided)))

(defun check (&key (verbose nil) (limit nil) (stride 1))
  "Returns (values PASS FAIL). A file counts once: it passes when the
   parity holds AND both canonicalisers agree."
  (let ((pass 0) (fail 0) (refused 0) (samples '()))
    (dolist (file (xml-files :limit limit :stride stride))
      (progn
        (progn
            (let ((pieces (handler-case
                              (nav:pd-from-scaffold (nav:scaffold-parse file))
                            (error () nil))))
              (if (null pieces)
                  (incf refused)
                  (handler-case
                      (let ((handler (nav:make-c14n-handler)))
                        ;; BOTH canonicalisers start from the SAME piece
                        ;; document. Driving one from STP compared two
                        ;; representations instead — see PIECE-EMIT-EVENTS.
                        (nav:piece-emit-events pieces handler)
                        (multiple-value-bind (ok source sink bad)
                            (nav:census-parity pieces handler)
                          (let* ((via-events (nav:c14n-result handler))
                                 (via-pieces (nav:piece-to-c14n-octets pieces))
                                 (agree (equalp via-events via-pieces)))
                            (cond
                              ((and ok agree) (incf pass))
                              (t (incf fail)
                                 (when (< (length samples) 5)
                                   (push (list (file-namestring file)
                                               :parity ok :mismatched bad
                                               :source source :sink sink
                                               :agree agree
                                               :lengths (list (length via-events)
                                                              (length via-pieces)))
                                         samples)))))))
                    (error (c)
                      (incf fail)
                      (when (< (length samples) 5)
                        (push (list (file-namestring file) :error
                                    (subseq (princ-to-string c)
                                            0 (min 120 (length (princ-to-string c)))))
                              samples)))))))))
    (when verbose
      (format t "~&~%  ---- c14n parity + cross-implementation ----~%")
      (format t "  pass ~D, fail ~D, refused ~D~%" pass fail refused)
      (dolist (s (reverse samples)) (format t "    ~S~%" s)))
    (values pass fail)))
