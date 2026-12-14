;;;; protocol.lisp — cl-xml-vocabularies/unicode's protocol: what every
;;;; backend shares (internal record of 2026-12-12; the convention of internal record of 2026-12-11 round 2,
;;;; internal record of 2026-12-11). The operations themselves
;;;; are not defined here: the backend loaded in place defines each exported
;;;; operation as a plain function (mechanism (b), measured equal to the
;;;; direct call), so there is no generic function on a per-character path.
;;;; What is here is what a caller handles whichever backend answers: the
;;;; conditions, and the names of the operations a backend may declare.

(in-package #:cl-xml-vocabularies/unicode)

(defparameter +unicode-operations+
  '(general-category category-predicate category-ranges block-of block-ranges
    combining-class decomposition-mapping composition-exclusion-p
    decimal-digit-value numeric-value case-fold normalize
    owned-upper-case owned-lower-case owned-casefold owned-normalize)
  "The operations of the protocol, by name: what PROVIDER-OPERATIONS lists a
   backend as answering (a name, or (NAME :PARTIAL) where it answers some code
   points and not others), and what OPEN-UNICODE's :REQUIRE may name.")

(define-condition unicode-version-unavailable (error)
  ((provider :initarg :provider :initform nil :reader unicode-version-unavailable-provider)
   (requested :initarg :requested :reader unicode-version-unavailable-requested)
   (held :initarg :held :initform '() :reader unicode-version-unavailable-held))
  (:report (lambda (c s)
             (format s "Unicode provider ~s holds Unicode ~{~a~^, ~}, not ~a"
                     (unicode-version-unavailable-provider c) (unicode-version-unavailable-held c)
                     (unicode-version-unavailable-requested c))))
  (:documentation "A backend asked for a Unicode version it does not hold: REFUSED (decision
   2427), when the handle is opened or the version bound, never during a call. HELD names the
   versions the backend holds. A backend's own refusals are kinds of it (the owned backend's
   UNICODE-VERSION-REFUSED and UNICODE-PACK-ABSENT, with their own reports)."))

(define-condition unicode-version-fallback (warning)
  ((provider :initarg :provider :initform nil :reader unicode-version-fallback-provider)
   (requested :initarg :requested :reader unicode-version-fallback-requested)
   (answered :initarg :answered :reader unicode-version-fallback-answered))
  (:report (lambda (c s)
             (format s "Unicode provider ~s answers Unicode ~a for a request for ~a: the caller asked for the fallback"
                     (unicode-version-fallback-provider c) (unicode-version-fallback-answered c)
                     (unicode-version-fallback-requested c))))
  (:documentation "Signalled when the caller ASKED for a fallback (OPEN-UNICODE :FALLBACK T)
   and got one: the backend's own version answers instead of the one requested, and
   UNICODE-VERSION of the handle says which (decision of 2026-12-11)."))

(define-condition unicode-provider-absent (error)
  ((provider :initarg :provider :reader unicode-provider-absent-provider))
  (:report (lambda (c s)
             (format s "Unicode provider ~s is not available in ~a ~a"
                     (unicode-provider-absent-provider c) (lisp-implementation-type)
                     (lisp-implementation-version))))
  (:documentation "A backend that cannot answer in this Lisp at all (sb-unicode on CCL)."))

(define-condition unicode-operation-unsupported (error)
  ((provider :initarg :provider :reader unicode-operation-unsupported-provider)
   (operation :initarg :operation :reader unicode-operation-unsupported-operation))
  (:report (lambda (c s)
             (format s "Unicode provider ~s does not answer ~(~a~)"
                     (unicode-operation-unsupported-provider c) (unicode-operation-unsupported-operation c))))
  (:documentation "An operation the backend does not answer: signalled by OPEN-UNICODE when
   :REQUIRE names it, so a gap is found when the handle is made, not halfway through a run;
   and by the operation itself when called regardless."))
