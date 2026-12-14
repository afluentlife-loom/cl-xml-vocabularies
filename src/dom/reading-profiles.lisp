;;;; reading-profiles.lisp — the readings a user may choose (internal record of 2026-12-09, decisions of 2026-12-06, 2026-12-06)
;;;;
;;;; Where the specification, the W3C test suites and other processors part, the project's
;;;; decision is the DEFAULT reading and the others are a user's choice (David, decision
;;;; 1508: "Any discrepancy between the spec, tests, and Saxon might ultimately be decided in
;;;; any of those directions so I'm wondering if that could be a user choice?"). The design is
;;;; internal record of 2026-12-06.
;;;;
;;;;   - A READING-SWITCH is one such point: its values (the first the default), its value in
;;;;     each of the three bundles, the values that depart from the text, the sections, and
;;;;     the sites that read it. DEFINE-READING-SWITCH registers one and REFUSES a switch that
;;;;     does not name its value in every bundle, so a bundle covers every switch by
;;;;     construction (readings.lisp's one-flag argument, kept).
;;;;   - A READING-PROFILE is a bundle and the switches a caller named over it. Immutable once
;;;;     made: it has readers and no writers. MAKE-READING-PROFILE refuses an unknown bundle,
;;;;     switch or value with an engine code in the readings namespace (READING-REFUSED), as
;;;;     internal record of 2026-12-03's NONCONFORMING is minted in the conformance one.
;;;;   - READING answers a switch's value under *READING-PROFILE*. NIL there (the default):
;;;;     no profile was asked for, every switch at the default bundle's value, and
;;;;     *STRICT-READINGS* as the caller bound it — the engine as it was before this file.
;;;;   - The bundles are three and no more: :DEFAULT (the project's decisions), :STRICT-TEXT
;;;;     (every switch at the text's reading, and *STRICT-READINGS* T) and :SUITE-COMPATIBLE
;;;;     (every switch at the W3C suites' reading where a suite has one; elsewhere the
;;;;     default's — lower-version-stylesheets too, since the suite honours a lower stylesheet
;;;;     version on more rows than it overrides it: decision of 2026-12-09, internal record of 2026-12-09). None is named after another processor. *STRICT-READINGS* stays the one
;;;;     flag for readings beyond the REC: a profile binds it, T under :STRICT-TEXT and NIL
;;;;     otherwise, and it is not a switch.
;;;;   - The processor level (EVAL:*XSLT-PROCESSOR-VERSION*) is carried by a profile when the
;;;;     caller names one (:PROCESSOR-LEVEL), and set by no bundle: a level, not a reading.
;;;;
;;;; A profile reaches the engine at the API doors only (ENTER-READINGS: XSLT:TRANSFORM,
;;;; XSLT:COMPILE-STYLESHEET, XSLT:TRANSFORM-TO-STRING, XQ:EVALUATE-XQUERY): one special
;;;; binding a call. A compiled stylesheet carries the profile it was compiled under, and a
;;;; prepared run of it refuses a different one (READINGS-DIFFER): the readings are decided
;;;; when the stylesheet is compiled. A door that binds a profile keeps a record of the readings
;;;; that decided part of its run, and a dynamic error leaving the run after one did is said
;;;; again naming them (CALL-AT-READING-DOOR, READING-NAMED-ERROR; internal record of 2026-12-09, decision of 2026-12-09).
;;;; test/engine-gaps.lisp's TEST-PLAN-0827-READING-REGISTRY
;;;; holds the registry and the read sites in src/ to one set.

(in-package #:cl-xml-vocabularies/dom)

(defparameter +readings-namespace+ "urn:cl-xml-vocabularies:readings"
  "The namespace of the reading profile's engine codes (UNKNOWN-READING, INCOMPLETE-SWITCH,
   READINGS-DIFFER) and of its system property: this implementation's own.")

(defparameter +reading-bundles+ '(:default :strict-text :suite-compatible)
  "The three bundles, and no more: default, strict-text and suite-compatible.")

(define-condition reading-refused (error)
  ((code :initarg :code :reader reading-refused-code)
   (what :initarg :what :reader reading-refused-what))
  (:report (lambda (c s)
             (format s "Q{~a}~a ~a" +readings-namespace+
                     (reading-refused-code c) (reading-refused-what c))))
  (:documentation "A reading refused: CODE, a local name in +READINGS-NAMESPACE+ —
   UNKNOWN-READING (a bundle, switch or value the registry does not know), INCOMPLETE-SWITCH
   (a switch defined without a value in every bundle, or with a value it does not list) or
   READINGS-DIFFER (a prepared stylesheet run under a profile it was not compiled under)."))

(defun refuse-reading (code control &rest arguments)
  (error 'reading-refused :code code :what (apply #'format nil control arguments)))

(defclass reading-switch ()
  ((name :initarg :name :reader reading-switch-name
         :documentation "A keyword, e.g. :LOWER-VERSION-STYLESHEETS.")
   (languages :initarg :languages :initform '() :reader reading-switch-languages
              :documentation "Where it applies: (:XSLT), (:XQUERY :XPATH) …")
   (values :initarg :values :reader reading-switch-values
           :documentation "The values, keywords, the first the default bundle's.")
   (bundles :initarg :bundles :reader reading-switch-bundles
            :documentation "A plist, bundle -> value, naming every bundle.")
   (departs :initarg :departs :initform '() :reader reading-switch-departs
            :documentation "The values that depart from the text.")
   (sections :initarg :sections :initform '() :reader reading-switch-sections
             :documentation "((SPEC-KEY ANCHOR) …): tools/spec-queries.lisp's keys and ids.")
   (read-at :initarg :read-at :initform :compile :reader reading-switch-read-at
            :documentation ":COMPILE (preferred) or :RUN.")
   (sites :initarg :sites :initform '() :reader reading-switch-sites
          :documentation "The qualified names (strings) of the functions that call READING
   for it: the drift guard holds them to the calls in src/.")
   (governs :initarg :governs :initform nil :reader reading-switch-governs
            :documentation "How its cases are found: catalogue cases, booking tables.")
   (doc :initarg :doc :initform nil :reader reading-switch-doc))
  (:documentation "One row of the registry of readings a user may choose (decision of 2026-12-06)."))

(defmethod print-object ((switch reading-switch) stream)
  (print-unreadable-object (switch stream :type t)
    (format stream "~(~a~)" (reading-switch-name switch))))

(defvar *reading-switches* '()
  "THE REGISTRY: every READING-SWITCH, in the order defined (DEFINE-READING-SWITCH).")

(defun find-reading-switch (name &optional (refuse t))
  "The READING-SWITCH named NAME; NIL, or with REFUSE an UNKNOWN-READING, when none is."
  (or (find name *reading-switches* :key #'reading-switch-name)
      (and refuse (refuse-reading "UNKNOWN-READING" "no reading switch is named ~(~s~)" name))))

(defun register-reading-switch (switch)
  "SWITCH into the registry, replacing one of its name — or REFUSED (INCOMPLETE-SWITCH) when
   it has no value, a bundle it does not name, or a bundle, departing value or read time
   outside what it lists."
  (let ((name (reading-switch-name switch))
        (values (reading-switch-values switch))
        (bundles (reading-switch-bundles switch)))
    (unless (and (keywordp name) values (every #'keywordp values))
      (refuse-reading "INCOMPLETE-SWITCH" "switch ~(~s~) names no values" name))
    (dolist (bundle +reading-bundles+)
      (let ((value (getf bundles bundle :absent)))
        (cond ((eq value :absent)
               (refuse-reading "INCOMPLETE-SWITCH" "switch ~(~s~) names no value in bundle ~(~a~)"
                               name bundle))
              ((not (member value values))
               (refuse-reading "INCOMPLETE-SWITCH" "switch ~(~s~) gives bundle ~(~a~) ~(~s~), not one of ~(~s~)"
                               name bundle value values)))))
    (loop for (bundle) on bundles by #'cddr
          unless (member bundle +reading-bundles+)
            do (refuse-reading "INCOMPLETE-SWITCH" "switch ~(~s~) names ~(~s~), which is no bundle"
                               name bundle))
    (unless (eq (getf bundles :default) (first values))
      (refuse-reading "INCOMPLETE-SWITCH" "switch ~(~s~): its first value must be the default bundle's"
                      name))
    (unless (subsetp (reading-switch-departs switch) values)
      (refuse-reading "INCOMPLETE-SWITCH" "switch ~(~s~) departs with a value it does not list" name))
    (unless (member (reading-switch-read-at switch) '(:compile :run))
      (refuse-reading "INCOMPLETE-SWITCH" "switch ~(~s~) is read at neither :compile nor :run" name))
    (setf *reading-switches*
          (append (remove name *reading-switches* :key #'reading-switch-name) (list switch)))
    switch))

(defmacro define-reading-switch (name &key languages values bundles departs sections
                                           (read-at :compile) sites governs doc)
  "Register the READING-SWITCH NAME (a keyword): VALUES the keywords it may take, the first
   the default bundle's; BUNDLES a plist naming its value in EVERY bundle (refused otherwise,
   INCOMPLETE-SWITCH); DEPARTS the values that depart from the text; SECTIONS ((SPEC-KEY
   ANCHOR) …); READ-AT :COMPILE or :RUN; SITES the qualified names of the functions that
   read it; GOVERNS how its cases are found; DOC what it decides."
  `(register-reading-switch
    (make-instance 'reading-switch :name ,name :languages ',languages :values ',values
                                   :bundles ',bundles :departs ',departs :sections ',sections
                                   :read-at ,read-at :sites ',sites :governs ,governs :doc ,doc)))

(defvar *reading-profile* nil
  "The READING-PROFILE in force, or NIL: none asked for, every switch at the default
   bundle's value and *STRICT-READINGS* as the caller bound it. Bound at an API door
   (ENTER-READINGS) or by WITH-READINGS, never set.")

(defclass reading-profile ()
  ((bundle :initarg :bundle :reader reading-profile-bundle
           :documentation "One of +READING-BUNDLES+.")
   (settings :initarg :settings :initform '() :reader reading-profile-settings
             :documentation "((SWITCH . VALUE) …): the switches the caller named over the
   bundle, in the order named; every other switch reads its bundle's value.")
   (processor-level :initarg :processor-level :initform nil
                    :reader reading-profile-processor-level
                    :documentation "NIL (the level in force), :3.0 or :4.0: carried, set by
   no bundle."))
  (:documentation "The readings one transformation or query is made under: immutable once
   made (MAKE-READING-PROFILE)."))

(defun reading-profile-description (&optional (profile *reading-profile*))
  "The profile as a user reads it: its bundle, then each switch it names as SWITCH=VALUE —
   `default' when none was asked for."
  (if (null profile)
      "default"
      (format nil "~(~a~)~:{ ~(~a~)=~(~a~)~}" (reading-profile-bundle profile)
              (mapcar (lambda (s) (list (car s) (cdr s))) (reading-profile-settings profile)))))

(defmethod print-object ((profile reading-profile) stream)
  (print-unreadable-object (profile stream :type t)
    (write-string (reading-profile-description profile) stream)))

(defun make-reading-profile (&rest overrides &key (bundle :default) processor-level
                             &allow-other-keys)
  "A READING-PROFILE: BUNDLE (:DEFAULT, :STRICT-TEXT or :SUITE-COMPATIBLE), PROCESSOR-LEVEL
   (NIL, :3.0 or :4.0) and every other key a switch named, its value one the switch lists.
   An unknown bundle, switch or value is REFUSED (UNKNOWN-READING)."
  (unless (member bundle +reading-bundles+)
    (refuse-reading "UNKNOWN-READING" "no reading bundle is named ~(~s~); the bundles are ~(~{~a~^, ~}~)"
                    bundle +reading-bundles+))
  (unless (member processor-level '(nil :3.0 :4.0))
    (refuse-reading "UNKNOWN-READING" "no processor level is ~s" processor-level))
  (let ((settings '()))
    (loop for (key value) on overrides by #'cddr
          unless (member key '(:bundle :processor-level))
            do (let ((switch (find-reading-switch key)))
                 (unless (member value (reading-switch-values switch))
                   (refuse-reading "UNKNOWN-READING" "switch ~(~a~) has no value ~(~s~); its values are ~(~{~a~^, ~}~)"
                                   key value (reading-switch-values switch)))
                 (unless (assoc key settings)
                   (push (cons key value) settings))))
    (make-instance 'reading-profile :bundle bundle :settings (nreverse settings)
                                    :processor-level processor-level)))

(defun reading (name &optional (profile *reading-profile*))
  "The value of the switch NAME under PROFILE: the one PROFILE names, else its bundle's,
   else (no profile) the default bundle's. An unknown NAME is refused (UNKNOWN-READING)."
  (let ((switch (find-reading-switch name)))
    (if (null profile)
        (first (reading-switch-values switch))
        (let ((named (assoc name (reading-profile-settings profile))))
          (if named
              (cdr named)
              (getf (reading-switch-bundles switch) (reading-profile-bundle profile)))))))

(defun resolve-readings (designator)
  "A READING-PROFILE from DESIGNATOR — NIL (none), a bundle keyword, a READING-PROFILE, or a
   plist for MAKE-READING-PROFILE (`(:bundle :strict-text :SWITCH :VALUE …)'); anything else
   refused (UNKNOWN-READING)."
  (typecase designator
    (null nil)
    (reading-profile designator)
    (keyword (make-reading-profile :bundle designator))
    (cons (apply #'make-reading-profile designator))
    (t (refuse-reading "UNKNOWN-READING" "~s names no reading profile" designator))))

(defun %strict-text-p (profile)
  (and profile (eq (reading-profile-bundle profile) :strict-text)))

(defun same-readings-p (a b)
  "Do profiles A and B (NIL: none asked) read alike — the same strictness and every
   registered switch the same value? The processor level is not a reading."
  (and (eq (%strict-text-p a) (%strict-text-p b))
       (every (lambda (switch)
                (let ((name (reading-switch-name switch)))
                  (eq (reading name a) (reading name b))))
              *reading-switches*)))

(defun call-with-readings (designator thunk)
  "THUNK called under the profile DESIGNATOR resolves to: *READING-PROFILE* bound to it,
   *STRICT-READINGS* T under :STRICT-TEXT and NIL under the other bundles, and the processor
   level the profile carries, if it carries one. DESIGNATOR NIL calls THUNK as it is."
  (let ((profile (resolve-readings designator)))
    (if (null profile)
        (funcall thunk)
        (let ((*reading-profile* profile)
              (*strict-readings* (%strict-text-p profile))
              (level (reading-profile-processor-level profile)))
          (if level
              (progv (list (find-symbol "*XSLT-PROCESSOR-VERSION*" "CL-XML-VOCABULARIES/EVAL"))
                  (list level)
                (funcall thunk))
              (funcall thunk))))))

(defmacro with-readings ((designator) &body body)
  "BODY under the reading profile DESIGNATOR names (CALL-WITH-READINGS): a bundle keyword, a
   READING-PROFILE, or a plist for MAKE-READING-PROFILE."
  `(call-with-readings ,designator (lambda () ,@body)))

(defun readings-for-door (designator &key prepared carried)
  "The profile an API door must bind, or NIL to go on as it is. DESIGNATOR is the door's
   :READINGS. PREPARED: the door runs a compiled stylesheet, whose CARRIED profile (NIL:
   compiled under none) the run must keep — a different one asked for, by DESIGNATOR or by
   the profile in force, is REFUSED (READINGS-DIFFER)."
  (let* ((asked (resolve-readings designator))
         (target (if prepared
                     (let ((other (or asked *reading-profile*)))
                       (when (and other (not (same-readings-p carried other)))
                         (refuse-reading "READINGS-DIFFER"
                                         "the stylesheet was compiled under the readings ~a and is asked to run under ~a; compile it under those"
                                         (reading-profile-description carried)
                                         (reading-profile-description other)))
                       carried)
                     asked)))
    (and target
         (not (and *reading-profile*
                   (same-readings-p target *reading-profile*)
                   (eq (reading-profile-processor-level target)
                       (reading-profile-processor-level *reading-profile*))))
         target)))

(defvar *readings-decided* nil
  "NIL, or the API door's record of the readings that decided part of its run: a cons whose
   CAR lists (SWITCH . VALUE), newest first, one a switch and value (READING-DECIDES). Bound by
   CALL-AT-READING-DOOR, never set.")

(define-condition reading-named-error (error)
  ((original :initarg :original :reader reading-named-error-original)
   (readings :initarg :readings :reader reading-named-error-readings))
  (:report (lambda (c s)
             (let ((readings (reading-named-error-readings c)))
               (format s "~a~%  (under the reading~p ~{~a~^, ~}, which decided part of this run)"
                       (reading-named-error-original c) (length readings)
                       (mapcar (lambda (r) (format nil "~(~a=~a~)" (car r) (cdr r))) readings)))))
  (:documentation "A dynamic error ORIGINAL that left an API door's run after READINGS, ((SWITCH
   . VALUE) …), decided part of it — said again naming them, as the command line says it
   (internal record of 2026-12-09, decision of 2026-12-09). Its report is ORIGINAL's, then the readings; its code is
   ORIGINAL's (XSLT::ERROR-CODE-QNAME reads through it)."))

(defun %static-error-p (condition)
  "Is CONDITION a static error — XPath's XPATH-STATIC-ERROR or XSLT's XSLT-COMPILATION-ERROR?
   Found by name: their systems load after this one."
  (loop for (name package) in '(("XPATH-STATIC-ERROR" "CL-XML-VOCABULARIES/EVAL")
                                ("XSLT-COMPILATION-ERROR" "CL-XML-VOCABULARIES/XSLT"))
        thereis (let ((class (and (find-package package) (find-symbol name package))))
                  (and class (find-class class nil) (typep condition class)))))

(defun call-at-reading-door (designator thunk)
  "THUNK under the profile DESIGNATOR names (CALL-WITH-READINGS) with the door's record of
   decided readings open (*READINGS-DECIDED*): a dynamic error leaving THUNK after a reading
   decided part of its run is signalled again as a READING-NAMED-ERROR naming those readings
   (internal record of 2026-12-09, decision of 2026-12-09). Here, at the door, not at the raising sites: inside the run
   (xsl:catch, try/catch) the error is the one raised, and a run no reading decided, a static
   error or a refusal goes on as raised. DESIGNATOR NIL (none asked at this door): THUNK as it
   is — so with no profile no error's description moves."
  (if (null designator)
      (funcall thunk)
      (let ((decided (list '())))
        (handler-bind ((error (lambda (e)
                                (when (and (car decided)
                                           (not (typep e '(or reading-named-error reading-refused)))
                                           (not (%static-error-p e)))
                                  (error 'reading-named-error
                                         :original e :readings (reverse (car decided)))))))
          (let ((*readings-decided* decided))
            (call-with-readings designator thunk))))))

(defmacro with-reading-door ((designator) &body body)
  "BODY under the profile DESIGNATOR names, as an API door runs it (CALL-AT-READING-DOOR): an
   error a reading chose named by it. NIL, BODY as it is. For a door that binds its readings
   itself rather than through ENTER-READINGS (XSLT:TRANSFORM-TO-STRING)."
  `(call-at-reading-door ,designator (lambda () ,@body)))

(defmacro enter-readings ((designator block-name &rest door-keys) form)
  "THE API DOOR: when READINGS-FOR-DOOR (DESIGNATOR, DOOR-KEYS :PREPARED and :CARRIED)
   names a profile to bind, return FORM's values from BLOCK-NAME under it — FORM the door's
   own call again, which then finds the profile in force and goes on — a dynamic error a
   reading chose named by it (CALL-AT-READING-DOOR). Otherwise nothing."
  (let ((profile (gensym "PROFILE")))
    `(let ((,profile (readings-for-door ,designator ,@door-keys)))
       (when ,profile
         (return-from ,block-name (call-at-reading-door ,profile (lambda () ,form)))))))
