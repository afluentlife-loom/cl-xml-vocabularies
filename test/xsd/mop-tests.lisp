;;;; mop-tests.lisp — MVP.2: one worked type by hand.
;;;;
;;;; Proof-of-concept for the MOP-based XSD type design. A Person
;;;; class declared by hand (not via the walker), using the
;;;; xsd-complex-class metaclass, verifies end-to-end that:
;;;;
;;;;   - make-instance is a usable constructor
;;;;   - required slots raise when missing
;;;;   - typep, subtypep, class-precedence-list work for free
;;;;   - :type enforcement runs (via safety 3 and/or check-type)
;;;;   - facets fire at slot-write time via slot-value-using-class
;;;;   - inheritance accumulates facets along the CPL (so a subclass
;;;;     adds constraints on top of the base's)
;;;;
;;;; If all these pass, MVP.2 is done and MVP.3 (walker emits defclass)
;;;; is the next step.

(in-package #:cl-xml-vocabularies/xsd-test)

;;; ===================================================================
;;; Hand-written Person / Employee using the xsd-complex-class metaclass
;;; ===================================================================
;;;
;;; These classes live in the test package's namespace for test
;;; isolation. Slot names are intentionally lowercase idiomatic CL
;;; — for the walker-driven case they'd be preserve-case matching
;;; the XSD names.

(defclass person ()
  ((id        :initarg :id    :accessor person-id
              :xsd-name "id"
              :required t
              :facets ((:min-length . 1) (:max-length . 20)))
   (age       :initarg :age   :accessor person-age
              :xsd-name "age"
              :required nil
              :facets ((:min-inclusive . 0) (:max-inclusive . 150)))
   (nickname  :initarg :nickname :accessor person-nickname
              :xsd-name "nickname"
              :required nil))
  (:metaclass xsd:xsd-complex-class)
  (:target-namespace "urn:test:mvp2"))

;; Subclass — adds extra facets to the inherited `age` slot via
;; direct slot with same name (CLOS merges through CPL).
(defclass minor (person)
  ((age       :initarg :age   :accessor person-age
              :xsd-name "age"
              :required nil
              :facets ((:max-inclusive . 17)))   ; narrows: 0–17
   (school    :initarg :school :accessor minor-school
              :xsd-name "school"
              :required t))
  (:metaclass xsd:xsd-complex-class)
  (:target-namespace "urn:test:mvp2"))

;; Pattern steps (XSD 1.1 Part 2 §4.3.4.2): `tagged' declares one
;; pattern; `ab-tagged' narrows the inherited slot with TWO patterns on
;; its own step. A step's patterns OR; the two classes' steps AND.
(defclass tagged ()
  ((tag :initarg :tag :accessor tagged-tag
        :xsd-name "tag"
        :required nil
        :facets ((:pattern . "[a-z]+"))))
  (:metaclass xsd:xsd-complex-class)
  (:target-namespace "urn:test:mvp2"))

(defclass ab-tagged (tagged)
  ((tag :initarg :tag :accessor tagged-tag
        :xsd-name "tag"
        :required nil
        :facets ((:pattern . "a.*") (:pattern . "b.*"))))
  (:metaclass xsd:xsd-complex-class)
  (:target-namespace "urn:test:mvp2"))

;;; ===================================================================
;;; Cases
;;; ===================================================================

(defun test-mop-basic-make-instance ()
  (format t "~%=== MOP: make-instance with all slots ===~%")
  (let ((p (make-instance 'person :id "p1" :age 42 :nickname "Ace")))
    (check "instance created" (typep p 'person) t)
    (check "id slot populated" (person-id p) "p1")
    (check "age slot populated" (person-age p) 42)
    (check "nickname slot populated" (person-nickname p) "Ace")))

(defun test-mop-required-slot ()
  (format t "~%=== MOP: required slot missing raises ===~%")
  (check "raises when required :id omitted"
         (handler-case
             (progn (make-instance 'person :age 42) :no-error)
           (xsd:xsd-required-slot-missing () :raised))
         :raised)
  (check "condition names the missing slot"
         (handler-case
             (progn (make-instance 'person :age 42) :no-error)
           (xsd:xsd-required-slot-missing (c)
             (xsd::xsd-req-err-slot-name c)))
         "id"))

(defun test-mop-optional-slot ()
  (format t "~%=== MOP: optional slots may be omitted ===~%")
  (let ((p (make-instance 'person :id "p1")))
    (check "optional :age omitted ⇒ unbound, instance still made"
           (slot-boundp p 'age) nil)
    (check "id populated" (person-id p) "p1")))

(defun test-mop-facet-enforcement-range ()
  (format t "~%=== MOP: numeric range facets fire on slot-value ===~%")
  (check "age = 42 accepted"
         (progn (make-instance 'person :id "p1" :age 42) :ok) :ok)
  (check "age = 150 accepted (inclusive bound)"
         (progn (make-instance 'person :id "p1" :age 150) :ok) :ok)
  (check "age = 151 REJECTED"
         (handler-case
             (progn (make-instance 'person :id "p1" :age 151) :no-error)
           (xsd:xsd-slot-validation-error () :raised))
         :raised)
  (check "age = -1 REJECTED"
         (handler-case
             (progn (make-instance 'person :id "p1" :age -1) :no-error)
           (xsd:xsd-slot-validation-error () :raised))
         :raised))

(defun test-mop-facet-enforcement-length ()
  (format t "~%=== MOP: string length facets fire on slot-value ===~%")
  (check "id of length 5 accepted"
         (progn (make-instance 'person :id "alice") :ok) :ok)
  (check "id empty string REJECTED (min-length 1)"
         (handler-case
             (progn (make-instance 'person :id "") :no-error)
           (xsd:xsd-slot-validation-error () :raised))
         :raised)
  (check "id longer than 20 REJECTED"
         (handler-case
             (progn (make-instance 'person :id "aaaaaaaaaaaaaaaaaaaaaaaa")
                    :no-error)
           (xsd:xsd-slot-validation-error () :raised))
         :raised))

(defun test-mop-unknown-initarg ()
  (format t "~%=== MOP: unknown initarg rejected by metaclass check ===~%")
  ;; Standard CLOS validation can be silently disabled across the image
  ;; by any library's method adding &allow-other-keys to the shared-
  ;; initialize / initialize-instance GF. The metaclass enforces its
  ;; own unknown-initarg check via a make-instance specialisation that
  ;; runs BEFORE standard CLOS validation, so XSD authoring hygiene
  ;; doesn't depend on the image's accumulated GF state.
  (check "unknown :foo raises xsd-unknown-initarg"
         (handler-case
             (progn (make-instance 'person :id "p1" :foo 99) :no-error)
           (xsd:xsd-unknown-initarg () :raised))
         :raised)
  (check "condition names the offending initarg"
         (handler-case
             (progn (make-instance 'person :id "p1" :foo 99) :no-error)
           (xsd:xsd-unknown-initarg (c) (xsd::xsd-ui-err-initarg c)))
         :foo))

(defun test-mop-slot-setf-validation ()
  (format t "~%=== MOP: slot-value setters validate too ===~%")
  (let ((p (make-instance 'person :id "p1" :age 42)))
    (check "in-range setf accepted"
           (progn (setf (person-age p) 30) (person-age p)) 30)
    (check "out-of-range setf REJECTED"
           (handler-case
               (progn (setf (person-age p) 500) :no-error)
             (xsd:xsd-slot-validation-error () :raised))
           :raised)
    (check "after rejection, old value still intact"
           (person-age p) 30)))

(defun test-mop-inheritance-narrowing ()
  (format t "~%=== MOP: subclass narrows inherited facets via CPL merge ===~%")
  ;; minor inherits age's min-inclusive=0 from person, adds max-inclusive=17
  (check "minor with age 10 accepted"
         (progn (make-instance 'minor :id "m1" :age 10 :school "p.s.1")
                :ok)
         :ok)
  (check "minor with age 17 accepted (narrowed bound)"
         (progn (make-instance 'minor :id "m1" :age 17 :school "p.s.1")
                :ok)
         :ok)
  (check "minor with age 18 REJECTED (violates subclass max)"
         (handler-case
             (progn (make-instance 'minor :id "m1" :age 18 :school "p.s.1")
                    :no-error)
           (xsd:xsd-slot-validation-error () :raised))
         :raised)
  (check "minor with age -1 REJECTED (violates inherited min)"
         (handler-case
             (progn (make-instance 'minor :id "m1" :age -1 :school "p.s.1")
                    :no-error)
           (xsd:xsd-slot-validation-error () :raised))
         :raised)
  (check "minor without :school REJECTED (new required slot)"
         (handler-case
             (progn (make-instance 'minor :id "m1" :age 10) :no-error)
           (xsd:xsd-required-slot-missing () :raised))
         :raised)
  (check "minor missing inherited :id REJECTED"
         (handler-case
             (progn (make-instance 'minor :age 10 :school "p.s.1") :no-error)
           (xsd:xsd-required-slot-missing () :raised))
         :raised))

(defun test-mop-pattern-steps ()
  (format t "~%=== MOP: patterns OR within a class's step, AND across the CPL ===~%")
  (flet ((tag (v)
           (handler-case (progn (make-instance 'ab-tagged :tag v) :ok)
             (xsd:xsd-slot-validation-error () :raised))))
    (check "ab-tagged `abc': the first pattern of its step, and the base's" (tag "abc") :ok)
    (check "ab-tagged `bcd': the SECOND pattern of its step (ORed)" (tag "bcd") :ok)
    (check "ab-tagged `cde': the base's pattern only (ANDed: REJECTED)" (tag "cde") :raised)
    (check "ab-tagged `aBC': its step's pattern only (ANDed: REJECTED)" (tag "aBC") :raised)))

(defun test-mop-clos-introspection ()
  (format t "~%=== MOP: standard CLOS introspection Just Works ===~%")
  (check "(typep <person> 'person)"
         (typep (make-instance 'person :id "p1") 'person) t)
  (check "(typep <minor> 'person) — inheritance"
         (typep (make-instance 'minor :id "m1" :school "p.s.1") 'person) t)
  (check "(subtypep 'minor 'person)"
         (subtypep 'minor 'person) t)
  (check "(class-of <person>) is the class object"
         (eq (class-of (make-instance 'person :id "p1"))
             (find-class 'person))
         t)
  (let ((slots (closer-mop:class-slots (find-class 'person))))
    (check "person has 3 effective slots" (length slots) 3)
    (check "person slots are xsd-effective-slot-definitions"
           (every (lambda (s) (typep s 'xsd:xsd-effective-slot-definition))
                  slots)
           t))
  (let ((cpl (closer-mop:class-precedence-list (find-class 'minor))))
    (check "minor's CPL includes person"
           (not (null (member (find-class 'person) cpl))) t)))

(defun test-mop-target-namespace ()
  (format t "~%=== MOP: metaclass carries target-namespace ===~%")
  (check "person class target-namespace"
         (xsd:class-target-namespace (find-class 'person))
         "urn:test:mvp2")
  (check "minor inherits target-namespace (explicit, not inherited)"
         (xsd:class-target-namespace (find-class 'minor))
         "urn:test:mvp2"))
