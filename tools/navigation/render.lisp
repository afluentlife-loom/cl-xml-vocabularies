;;;; tools/navigation/render.lisp — the transit map of a UI's navigation, made end to end by the
;;;; engine (docs/design/ui-navigation-transit-map.md). Load it into a cold image of this tree and
;;;; call NAVIGATION-RENDER:RENDER with a chart, its journeys, its sessions and an output directory:
;;;;
;;;;   1. RUN-SESSIONS   the scripted sessions run on the chart (SCXML, the XForms-instance data
;;;;                     model over the journeys' form): their run trace, trace.xml;
;;;;   2. derive-map.xsl the map, map.xml, from the chart, the journeys and the trace;
;;;;   3. solve-witness.xsl  witnesses.xml: each station's smallest instance, or its refusal;
;;;;   4. CONFIRM        each witness checked by the engine, confirmations.xml: a fresh form given
;;;;                     the witness, the chart started on it and driven along the path, each
;;;;                     hop's guard evaluated by the chart's own data model before its event is
;;;;                     sent, the station reached or not; every guarded transition's guard read
;;;;                     there (the exits a user sees enabled); the scene target's fold of the form
;;;;                     there, scenes/STATION.xml;
;;;;   5. check-navigation.xsl  checks.xml, the navigation checks as observations;
;;;;   6. nav-dashboard.xsl  the pages: index.html (the map) and one page per station.
;;;;
;;;; Every stylesheet is run by the engine; nothing is drawn or derived in Lisp. Lisp runs the
;;;; chart and the form, which only the engine's SCXML and XForms systems can.

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28; the direct-load guard)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(handler-bind ((warning #'muffle-warning))
  (load-without-reload:load-without-reload "cl-xml-vocabularies-scxml/form-instance"))

(defpackage #:navigation-render
  (:use #:cl)
  (:local-nicknames (#:sc #:cl-xml-vocabularies-scxml)
                    (#:core #:cl-xml-vocabularies-scxml/core)
                    (#:xf #:cl-xml-vocabularies-xforms)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:eval #:cl-xml-vocabularies/eval))
  (:export #:render #:file #:uri #:spit #:run-xslt #:xpath-strings #:*tool*))

(in-package #:navigation-render)

(defparameter *tool* "tools/navigation/")

(defun file (rel)
  "REL from the system's root, unless it is absolute already."
  (if (uiop:absolute-pathname-p rel) (pathname rel) (asdf:system-relative-pathname "cl-xml-vocabularies" rel)))

(defun uri (path) (cl-xml-vocabularies/fn::path-to-file-uri (namestring (file path))))

(defun spit (path text)
  (ensure-directories-exist (file path))
  (with-open-file (o (file path) :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text o))
  path)

(defun xml-out (out)
  (if (search "<?xml" out :end2 (min 40 (length out))) out
      (concatenate 'string "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" (string #\Newline) out)))

(defvar *stylesheets* (make-hash-table :test #'equal))

(defun run-xslt (stylesheet source &rest parameters)
  "STYLESHEET (a file name in the tool's directory) over SOURCE (a path), PARAMETERS a plist of
   strings, and ROOT the repository's root as a URI (the stylesheets write what they name
   relative to it); the result's text."
  (let ((ss (or (gethash stylesheet *stylesheets*)
                (setf (gethash stylesheet *stylesheets*)
                      (xslt:parse-stylesheet-file (file (concatenate 'string *tool* stylesheet))))))
        (doc (dom::parse-file-with-base-uri (file source))))
    (xslt:transform-to-string ss doc :parameters (cons (cons "root" (uri ""))
                                                       (loop for (k v) on parameters by #'cddr collect (cons k v))))))

(defun xpath-strings (path expr)
  "EXPR over the document at PATH (prefixes n, t, svg and s bound): its items as strings."
  (let ((items (eval:evaluate-xpath
                expr :environment (eval:make-environment
                                   :context-item (dom::parse-file-with-base-uri (file path))
                                   :namespace-bindings '(("n" . "urn:cl-xml-vocabularies:navigation")
                                                         ("t" . "urn:cl-xml-vocabularies:scxml-trace")
                                                         ("svg" . "http://www.w3.org/2000/svg")
                                                         ("s" . "http://afluentlife.com/ns/ui-scene"))))))
    (mapcar (lambda (i) (if (stringp i) i (princ-to-string i)))
            (if (listp items) items (list items)))))

(defun tabbed (string) (uiop:split-string string :separator '(#\Tab)))

;;; ------------------------------------------------------------ the form and the chart

(defun fresh-form (form-path)
  (xf:make-form-model (dom:parse-xml (coerce (uiop:read-file-string (file form-path)) '(simple-array character (*))))))

(defun form-set (form leaf value)
  (let ((node (first (xf:form-model-eval form leaf))))
    (assert node () "no leaf ~a in the form" leaf)
    (xf:form-model-input form node value)))

(defun start-chart (chart-path form)
  (let* ((dm (sc:make-form-instance-datamodel form))
         (host (core:make-statechart-host))
         (session (sc:start-scxml host (sc:read-scxml-file (file chart-path)) :datamodel dm)))
    (core:run-until-idle host)
    (values session host dm)))

(defun run-sessions (chart-path sessions-path form-path)
  "Each scripted session on a fresh form and chart: the traces document's text."
  (with-output-to-string (o)
    (format o "<traces xmlns=\"~a\">~%" sc:+trace-namespace-uri+)
    (dolist (row (xpath-strings sessions-path
                                "for $s in /n:sessions/n:session return string-join(($s/@id, $s/* ! (if (self::n:input) then concat('i ', @ref, ' ', @value) else concat('e ', @name))), codepoints-to-string(9))"))
      (destructuring-bind (id &rest steps) (tabbed row)
        (let ((form (fresh-form form-path)))
          (multiple-value-bind (session host) (start-chart chart-path form)
            (dolist (step steps)
              (let* ((sp (position #\Space step :start 2))
                     (kind (char step 0)))
                (if (char= kind #\i)
                    (form-set form (subseq step 2 sp) (subseq step (1+ sp)))
                    (sc:send-event session (subseq step 2)))
                (core:run-until-idle host)))
            (write-string (sc:host-trace-xml host id) o)))))
    (format o "</traces>~%")))

(defun xml-escape (s)
  (with-output-to-string (o)
    (loop for c across s do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
                              (#\> (write-string "&gt;" o)) (#\" (write-string "&quot;" o)) (t (write-char c o))))))

(defun confirm (chart-path form-path map-path witnesses-path out)
  "Each witness checked by the engine (see the header): confirmations.xml's text; the scenes
   written under OUT/scenes/."
  (let ((conds (mapcar #'tabbed (xpath-strings map-path "/n:map/n:transition[@cond] ! concat(@id, codepoints-to-string(9), @cond)"))))
    (with-output-to-string (o)
      (format o "<confirmations xmlns=\"urn:cl-xml-vocabularies:navigation\">~%")
      (dolist (row (xpath-strings witnesses-path
                                  "let $t := codepoints-to-string(9), $nl := codepoints-to-string(10), $us := codepoints-to-string(166)
                                   return for $w in /n:witnesses/n:witness
                                   return string-join(($w/@station, string-join($w/n:set ! concat(@leaf, '=', @value), $nl),
                                                       string-join($w/n:hop ! string-join((@transition, @event, @to, string(@cond)), $us), $nl)), $t)"))
        (destructuring-bind (station sets hops) (tabbed row)
          (let ((form (fresh-form form-path)))
            (dolist (s (remove "" (uiop:split-string sets :separator '(#\Newline)) :test #'string=))
              (let ((eq (position #\= s))) (form-set form (subseq s 0 eq) (subseq s (1+ eq)))))
            (multiple-value-bind (session host dm) (start-chart chart-path form)
              (let ((guards '()) (path-ok t))
                (dolist (h (remove "" (uiop:split-string hops :separator '(#\Newline)) :test #'string=))
                  (destructuring-bind (tid event to cond) (uiop:split-string h :separator (list (code-char 166)))
                    (unless (string= cond "")
                      (push (list tid (and (ignore-errors (core:dm-condition dm cond)) t)) guards))
                    (sc:send-event session event)
                    (core:run-until-idle host)
                    (unless (core:session-in-state-p session to) (setf path-ok nil))))
                (let* ((arrived (and path-ok (core:session-in-state-p session station)))
                       (scene (xf::make-scene-session form))
                       (fold (xf::scene-player-svg (xf::scene-session-player scene)))
                       (scene-path (format nil "~ascenes/~a.xml" out station)))
                  (spit scene-path (xml-out fold))
                  (format o "  <confirmation station=\"~a\" arrived=\"~a\" guards=\"~d\" guards-held=\"~d\" active=\"~a\" scene=\"scenes/~a.xml\">~%"
                          station (if arrived "true" "false") (length guards) (count t guards :key #'second)
                          (xml-escape (format nil "~{~a~^ ~}" (core:session-active-ids session))) station)
                  (dolist (g (reverse guards))
                    (format o "    <guard transition=\"~a\" held=\"~a\"/>~%" (first g) (if (second g) "true" "false")))
                  (dolist (c conds)
                    (format o "    <exit transition=\"~a\" enabled=\"~a\"/>~%" (first c)
                            (if (ignore-errors (core:dm-condition dm (second c))) "true" "false")))
                  (format o "  </confirmation>~%")))))))
      (format o "</confirmations>~%"))))

;;; ------------------------------------------------------------ the whole

(defun render (&key (chart (concatenate 'string *tool* "booking.scxml"))
                    (journeys (concatenate 'string *tool* "booking.journeys.xml"))
                    (sessions (concatenate 'string *tool* "booking.sessions.xml"))
                    out (pages t) (twice t))
  "The map of CHART made in OUT (a directory, from the system's root, ending in /): trace.xml,
   map.xml, witnesses.xml, confirmations.xml, scenes/, checks.xml and, when PAGES, the pages.
   Returns a plist of what was made and the render checks."
  (let* ((form (namestring (merge-pathnames (first (xpath-strings journeys "string(/n:journeys/@form)"))
                                            (file journeys))))
         (trace (spit (format nil "~atrace.xml" out) (xml-out (run-sessions chart sessions form))))
         (map (spit (format nil "~amap.xml" out)
                    (xml-out (run-xslt "derive-map.xsl" chart "journeys" (uri journeys) "trace" (uri trace)
                                       "chart-name" (enough-namestring (file chart) (file "")))))))
    (let* ((witnesses (spit (format nil "~awitnesses.xml" out) (xml-out (run-xslt "solve-witness.xsl" map))))
           (confirmations (spit (format nil "~aconfirmations.xml" out)
                                (xml-out (confirm chart form map witnesses out))))
           (checks (spit (format nil "~achecks.xml" out) (xml-out (run-xslt "check-navigation.xsl" map))))
           (made (list :trace trace :map map :witnesses witnesses :confirmations confirmations :checks checks)))
      (when pages
        (let ((names (cons "index" (xpath-strings map "/n:map/n:station/string(@id)"))))
          (dolist (p names)
            (flet ((one () (run-xslt "nav-dashboard.xsl" map "page" p "base" (uri map)
                                     "witnesses" (uri witnesses) "confirmations" (uri confirmations)
                                     "checks" (uri checks))))
              (let ((a (one)))
                (spit (format nil "~a~a.html" out (if (string= p "index") "index" (concatenate 'string "station-" p))) a)
                (when twice
                  (push (list p (length a) (string= a (one))) (getf made :renders))))))))
      made)))
