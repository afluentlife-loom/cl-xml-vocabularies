;;;; http3/test/names.lisp — the names before internal record of 2026-12-17 (cl-selvedge-*,
;;;; 2026-12-17) and before them (selvedge-*, 2026-10-26), kept for a
;;;; transition: each old package name a nickname of its new package (the
;;;; cl- prefix leading, David: "I'd keep the cl- prefix since we'd have
;;;; swift and maybe rust versions"; the stack now in cl-xml-vocabularies,
;;;; its packages named under that project's CL-XML-VOCABULARIES/*), and each
;;;; old system one that loads only its new one, so what still asks for the
;;;; old names keeps loading. The old systems are found where the gate's
;;;; registry finds every tracked .asd's directory (src/net/*/).

(in-package #:cl-selvedge-http3-test)

(defparameter +renamed-packages+
  '(("SELVEDGE-QUIC" . "CL-XML-VOCABULARIES/NET-QUIC") ("CL-SELVEDGE-QUIC" . "CL-XML-VOCABULARIES/NET-QUIC")
    ("SELVEDGE-QUIC-TEST" . "CL-XML-VOCABULARIES/NET-QUIC-TEST") ("CL-SELVEDGE-QUIC-TEST" . "CL-XML-VOCABULARIES/NET-QUIC-TEST")
    ("SELVEDGE-HTTP" . "CL-XML-VOCABULARIES/NET-HTTP") ("CL-SELVEDGE-HTTP" . "CL-XML-VOCABULARIES/NET-HTTP")
    ("SELVEDGE-HTTP-TEST" . "CL-XML-VOCABULARIES/NET-HTTP-TEST") ("CL-SELVEDGE-HTTP-TEST" . "CL-XML-VOCABULARIES/NET-HTTP-TEST")
    ("SELVEDGE-HTTP2" . "CL-XML-VOCABULARIES/NET-HTTP2") ("CL-SELVEDGE-HTTP2" . "CL-XML-VOCABULARIES/NET-HTTP2")
    ("SELVEDGE-HTTP2-TEST" . "CL-XML-VOCABULARIES/NET-HTTP2-TEST") ("CL-SELVEDGE-HTTP2-TEST" . "CL-XML-VOCABULARIES/NET-HTTP2-TEST")
    ("SELVEDGE-HTTP3" . "CL-XML-VOCABULARIES/NET-HTTP3") ("CL-SELVEDGE-HTTP3" . "CL-XML-VOCABULARIES/NET-HTTP3")
    ("SELVEDGE-HTTP3-TEST" . "CL-XML-VOCABULARIES/NET-HTTP3-TEST") ("CL-SELVEDGE-HTTP3-TEST" . "CL-XML-VOCABULARIES/NET-HTTP3-TEST"))
  "Each old package name and the package it names now (internal record of 2026-12-17: the
cl-selvedge-* names before it, the selvedge-* names before 2026-10-26).")

(defparameter +renamed-systems+
  '(("selvedge-quic" . "cl-selvedge-quic") ("selvedge-quic/endpoint" . "cl-selvedge-quic/endpoint")
    ("selvedge-quic/test" . "cl-selvedge-quic/test")
    ("selvedge-http" . "cl-selvedge-http") ("selvedge-http/test" . "cl-selvedge-http/test")
    ("selvedge-http2" . "cl-selvedge-http2") ("selvedge-http2/server" . "cl-selvedge-http2/server")
    ("selvedge-http2/test" . "cl-selvedge-http2/test")
    ("selvedge-http3" . "cl-selvedge-http3") ("selvedge-http3/test" . "cl-selvedge-http3/test")
    ("cl-selvedge-quic" . "cl-xml-vocabularies/net-quic")
    ("cl-selvedge-quic/endpoint" . "cl-xml-vocabularies/net-quic-endpoint")
    ("cl-selvedge-quic/test" . "cl-xml-vocabularies/net-quic-test")
    ("cl-selvedge-http" . "cl-xml-vocabularies/net-http") ("cl-selvedge-http/test" . "cl-xml-vocabularies/net-http-test")
    ("cl-selvedge-http2" . "cl-xml-vocabularies/net-http2")
    ("cl-selvedge-http2/server" . "cl-xml-vocabularies/net-http2-server")
    ("cl-selvedge-http2/test" . "cl-xml-vocabularies/net-http2-test")
    ("cl-selvedge-http3" . "cl-xml-vocabularies/net-http3") ("cl-selvedge-http3/test" . "cl-xml-vocabularies/net-http3-test"))
  "Each old system name and the one it loads: the selvedge-* names (before
2026-10-26) load the cl-selvedge-* ones, and those (before internal record of 2026-12-17) the
cl-xml-vocabularies/net-* systems.")

(defun run-names ()
  "The old names still load and name the new things. Return the number
passed and the number failed."
  (setf *results* '())
  (check "each old package name is its new package, by name the new one"
         (mapcar #'cdr +renamed-packages+)
         (mapcar (lambda (pair)
                   (let ((old (find-package (car pair))) (new (find-package (cdr pair))))
                     (and old (eq old new) (package-name new))))
                 +renamed-packages+))
  (check "each old system loads, and depends on its new one and nothing else"
         (mapcar (lambda (pair) (list (cdr pair))) +renamed-systems+)
         (mapcar (lambda (pair)
                   ;; (:require X), as cl-xml-vocabularies writes an edge to a
                   ;; tier system, is the edge to X
                   (handler-case (progn (asdf:load-system (car pair))
                                        (mapcar (lambda (d) (if (and (consp d) (eq (first d) :require))
                                                                (string-downcase (string (second d)))
                                                                d))
                                                (asdf:system-depends-on (asdf:find-system (car pair)))))
                     (error (e) (princ-to-string e))))
                 +renamed-systems+))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&NAMES: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
