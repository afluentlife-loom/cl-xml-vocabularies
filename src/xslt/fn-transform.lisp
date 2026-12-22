(in-package #:cl-xml-vocabularies/xslt)

;;;; fn:transform — F&O 3.1 §16.3.2 @func-transform.
;;;;
;;;; "Invokes a transformation using a dynamically-loaded XSLT
;;;; stylesheet." This engine IS an XSLT 3.0 processor, so the function
;;;; is the engine's own TRANSFORM behind the option map: the stylesheet
;;;; (a location, node or text — or a package by name from the package
;;;; library), the invocation (call-function, call-template or
;;;; apply-templates, chosen in the order the REC gives), the parameters,
;;;; and the delivery format of every result. It lives in the xslt
;;;; system because fn cannot depend on the engine.
;;;;
;;;; Not supported, and refused as the REC says to refuse an API gap —
;;;; err:FOXT0001, `the XSLT processor API does not support some
;;;; requested feature': template-params and tunnel-params, whose
;;;; initial-template values TRANSFORM has no entry for.

(defparameter +fn-transform-stylesheet-options+
  '("stylesheet-location" "stylesheet-node" "stylesheet-text"
    "package-location" "package-node" "package-text" "package-name")
  "The options that name the stylesheet; exactly one may be supplied
   (F&O 3.1 §16.3.2: `exactly one of the following').")

(defparameter +fn-transform-options-40+
  '("base-output-uri" "cache" "delivery-format" "enable-assertions" "enable-messages"
    "enable-trace" "function-params" "global-context-item" "initial-function"
    "initial-match-selection" "initial-mode" "initial-template" "package-location"
    "package-name" "package-node" "package-text" "package-version" "post-process"
    "requested-properties" "serialization-params" "source-location" "source-node"
    "static-params" "stylesheet-base-uri" "stylesheet-location" "stylesheet-node"
    "stylesheet-params" "stylesheet-text" "template-params" "trusted" "tunnel-params"
    "vendor-options" "xslt-version")
  "The option names spec:fn-40#func-transform “fn:transform”'s fn:transform table describes (read from the
   draft's func-transform section, 2026-10-12) — under 4.0 `The option parameter
   conventions apply to this map', so any other string key is err:XPTY0004
   (FN::%OPTIONS-MAP, spec:fn-40#options “Options”: `Use of an option keyword that is not
   defined in the specification and is not known to the implementation now
   results in a dynamic error; previously it was ignored'). QT4
   fn-transform-48a.")

(defun %fn-transform-option (options key)
  "(values VALUE PRESENT-P) for KEY in the OPTIONS map."
  (xm:map-lookup options key))

(defun %fn-transform-string (value)
  "A string-typed option VALUE, atomized: a single item, a node's
   string value (transform-008 builds its stylesheet-location as the
   text of an xsl:map-entry body), an atomic value's lexical form."
  (let ((v (if (consp value) (car value) value)))
    (if (cl-xml-vocabularies/dom:node-p v)
        (cl-xml-vocabularies/dom:string-value v)
        (princ-to-string (xt:unwrap v)))))

(defun %fn-transform-name (qname)
  "An xs:QName option as the name TRANSFORM takes: the local name when
   it is in no namespace, else Q{uri}local."
  (let* ((q (xt:unwrap (if (consp qname) (first qname) qname)))
         (ns (cl-xml-vocabularies/fn:xpath-qname-namespace q))
         (local (cl-xml-vocabularies/fn:xpath-qname-local-name q)))
    (if (or (null ns) (string= ns ""))
        local
        (format nil "Q{~a}~a" ns local))))

(defun %fn-transform-static-base ()
  "The directory relative option URIs resolve against: the static base
   of the call (F&O 3.1 §16.3.2: `resolved against the static base URI of the
   fn:transform function call'), else the working directory."
  (or (cl-xml-vocabularies/fn:static-base-local-path)
      (host:default-directory)))

(defun %fn-transform-resolve (href)
  "HREF, a stylesheet or package location, as a pathname. A URI the host
   maps onto a local copy — *URI-RESOURCE-OVERRIDES*, the table fn:doc and
   fn:unparsed-text consult first (a QT3 environment's <resource uri=…>) —
   is that copy: until 2026-10-03 `http://www.w3.org/fots/fn/transform/
   render.xsl' was merged onto the static base as a relative PATH
   (…/fn/http:/www.w3.org/…), and 18 QT3 cases found no stylesheet.

   A RELATIVE href is looked up under its absolutized URI too, through
   the key fn:doc uses (FN::%OVERRIDE-KEY): F&O 3.1 §16.3.2 resolves it
   `against the static base URI of the fn:transform function call', and
   under a non-file static base (QT3 Walmsley's
   http://www.w3.org/2010/09/qt-fots-catalog/Walmsley/) the merge below
   has no local directory and fell to the working directory until
   2026-10-09 (d1e78807: FOXT0002, no stylesheet at <cwd>/render.xsl)."
  (or (let ((key (cl-xml-vocabularies/fn::%override-key href)))
        (and key (cl-xml-vocabularies/fn::uri-override key)))
      ;; a file: URI or a network-path reference (//host/p) is read only when
      ;; its authority names this machine (FN::LOCAL-FILE-URI-PATH; FOXT0002,
      ;; this door's `no stylesheet', otherwise) — until then file://host/p
      ;; merged as the relative host/p under the static base
      (if (or (and (> (length href) 5) (string-equal "file:" href :end2 5))
              (cl-xml-vocabularies/fn::network-path-reference-p href))
          (cl-xml-vocabularies/fn::local-file-uri-path href "FOXT0002" "fn:transform")
          (cl-xml-vocabularies/fn::refuse-network-path
           (merge-pathnames href (%fn-transform-static-base))
           "FOXT0002" "fn:transform"))))

(defun %fn-transform-uri-base (href)
  "HREF itself when it is an absolute URI in a scheme other than file —
   a static base TRANSFORM carries as given — else NIL."
  (let ((scheme (cl-xml-vocabularies/fn::parse-uri-scheme href)))
    (and scheme (string/= scheme "file") href)))

(defun %fn-transform-stylesheet-base (options)
  "The stylesheet's static base as TRANSFORM takes it — the pathname
   xsl:include and xsl:import resolve against, or an absolute URI string —
   or NIL for TRANSFORM's own default. F&O 3.1 §16.3.2: stylesheet-base-uri
   is `A string intended to be used as the static base URI of the principal
   stylesheet module', resolved against the static base (`transform/
   include.xsl', err-9a). Until 2026-10-03 it was ignored, so an included
   module was looked for in the working directory (22, 23, err-9a:
   XTSE0165).

   An absolute URI that is not a file (`http://www.example.com') is that
   URI, and so is a stylesheet-location of one when no stylesheet-base-uri
   is given — the module's base is where it was retrieved from, not the
   local copy the host mapped it to. Until 2026-10-12 every value was
   merged onto the static base as a PATH, and static-base-uri() in the
   stylesheet answered `…/fn/http:/www.example.com' or the local file
   (QT3 fn-transform-18/19/20/21/41).

   A stylesheet-node's default is the same: `The base URI of the node acts
   as the default for stylesheet-base-uri' (F&O 3.1 §16.3.2, the option
   table), so a node whose base URI is such a URI carries it. Until
   2026-10-21 only stylesheet-location's was read, and the node's became
   a module PATHNAME (QT3 fn-transform-42)."
  (let ((href (cl-xml-vocabularies/fn::%option-string options "stylesheet-base-uri" "fn:transform")))
    (if href
        (or (%fn-transform-uri-base href) (%fn-transform-resolve href))
        (let ((location (cl-xml-vocabularies/fn::%option-string options "stylesheet-location" "fn:transform"))
              (node (%fn-transform-single options "stylesheet-node")))
          (cond (location (%fn-transform-uri-base location))
                (node (let ((u (ignore-errors (nav:base-uri node))))
                        (and (stringp u) (%fn-transform-uri-base u)))))))))

(defun %fn-transform-enable-assertions (options)
  "Whether the transformation OPTIONS asks for runs with xsl:assert
   enabled: its enable-assertions option, `Type: xs:boolean Default: false()'
   (spec:fn-31#func-transform “16.3.2 fn:transform”'s option table;
   spec:fn-40#func-transform “18.3 fn:transform”). Bound as
   *XSL-ASSERTIONS-ENABLED* around the run (internal record of 2026-10-26 S6). The value given is
   converted to xs:boolean as spec:fn-31#options “1.5 Options” has it, `using
   the function conversion rules' (spec:fn-40#options “1.7 Options”: the
   coercion rules, which agree for xs:boolean), through the option converter
   the 4.0 functions share (%OPTION-COERCED): an xs:untypedAtomic or a node is
   cast, `true'/`1' enabling and `false'/`0' disabling, any other lexical form
   FORG0001; an array is its members; a map or a function FOTY0013; a string,
   a number, (), or more than one item XPTY0004. Until 2026-12-06 every value
   but true() disabled assertions with no error (internal record of 2026-12-06, decision of 2026-12-05)."
  (let ((v (cl-xml-vocabularies/fn::%option-coerced options "enable-assertions" "xs:boolean"
                                                            "fn:transform")))
    (and (member (xt:unwrap (if (and (consp v) (null (cdr v))) (car v) v)) '(:true t)) t)))

(defun %fn-transform-check-options (options)
  "F&O 3.1 §16.3.2's option table, under the option parameter conventions:
   a value that does not match its required type is err:XPTY0004 — the
   parameter options are maps (`\"stylesheet-params\": \"v\"', err-5),
   xslt-version an xs:decimal (`\"2.0\"' the string, err-4), the string
   options strings. Until 2026-10-03 such a value was used as it came or
   silently ignored."
  (flet ((check (key ok what)
           (multiple-value-bind (v present) (%fn-transform-option options key)
             (let ((v (if (and (consp v) (null (cdr v))) (car v) v)))
               (when (and present v (not (funcall ok v)))
                 (coded-error "err:XPTY0004 — fn:transform: option ~a must be ~a" key what))))))
    (dolist (key '("stylesheet-params" "static-params" "template-params" "tunnel-params"
                   "vendor-options" "serialization-params"))
      (check key #'xm:xdm-map-p "a map"))
    (check "xslt-version" (lambda (v) (or (integerp v) (cl-xml-vocabularies/xnum:xpath-decimal-p v)))
           "an xs:decimal")
    ;; the string options, `Type: xs:string', converted (%OPTION-STRING over the shared
    ;; converter): a node atomized, an array its members, () XPTY0004, a map FOTY0013.
    ;; Until 2026-12-06 any atomic value passed and a node or an array was XPTY0004, ()
    ;; the option absent (internal record of 2026-12-06). The six that name the stylesheet or package are
    ;; xs:string too, and read as converted (%FN-TRANSFORM-STYLESHEET); until 2026-12-06 they
    ;; were the first item printed: an array, a number or a map named a file, () `NIL'
    ;; (internal record of 2026-12-06, decision of 2026-12-06)
    (dolist (key '("delivery-format" "base-output-uri" "stylesheet-base-uri"
                   "stylesheet-location" "stylesheet-text" "package-location" "package-text"
                   "package-name" "package-version"))
      (cl-xml-vocabularies/fn::%option-string options key "fn:transform"))
    ;; cache, enable-messages, enable-trace: `Type: xs:boolean' (spec:fn-31#func-transform
    ;; “16.3.2 fn:transform”, spec:fn-40#func-transform “18.3 fn:transform”), each
    ;; `Default: Implementation-defined'. This processor acts on none of them, but the
    ;; value given is converted all the same (spec:fn-31#options “1.5 Options”), so one
    ;; the conversion refuses is its error, never a silent accept (internal record of 2026-12-06, decisions
    ;; 1340 and 1326; until 2026-12-06 any value was accepted)
    (dolist (key '("cache" "enable-messages" "enable-trace"))
      (cl-xml-vocabularies/fn::%option-coerced options key "xs:boolean" "fn:transform"))
    ;; 4.0 only: an option name the table does not describe
    ;; (+FN-TRANSFORM-OPTIONS-40+); 3.1 ignores it
    (when (eq ck:*language-version* :4.0)
      (cl-xml-vocabularies/fn::%options-map options +fn-transform-options-40+ "fn:transform"))))

(defun %fn-transform-check-requested-properties (options)
  "err:FOXT0001 when a requested-properties entry asks for a property this
   processor does not have. F&O 3.1 §16.3.2: `The keys in the map are
   QNames that could legitimately be supplied in a call to the XSLT
   system-property function; the values in the map are the requested
   settings of the corresponding property. The boolean values true() and
   false() are equivalent to the string values yes and no. As a special
   case, setting a value for xsl:version has no effect' — and of a request
   that cannot be met, `it may be more appropriate to raise an error
   [err:FOXT0001] indicating that no suitable XSLT processor is
   available'. There is one processor here, so a request it does not meet
   is that error; the answer compared is FN:SYSTEM-PROPERTY's own. Until
   2026-10-12 the option was ignored (QT3 fn-transform-69/71/73/75)."
  (let ((requested (%fn-transform-single options "requested-properties")))
    (when (xm:xdm-map-p requested)
      (xm:do-map (k v requested)
        (let* ((name (%fn-transform-name k))
               (value (let ((x (xt:unwrap (if (consp v) (car v) v))))
                        (case x (:true "yes") (:false "no") (t (%fn-transform-string x)))))
               (actual (fn-ns:|system-property|
                        (if (find #\{ name) name (format nil "Q{}~a" name)))))
          (unless (or (string= name "Q{http://www.w3.org/1999/XSL/Transform}version")
                      (string= value actual))
            (error "err:FOXT0001 — fn:transform: requested property ~a = ~s; ~
                    this processor's is ~s" name value actual)))))))

(defun %fn-transform-principal (parse)
  "The principal stylesheet module PARSE (a function of no arguments)
   answers — through %PRINCIPAL-MODULE, for stylesheet-location (a file or
   an archive part), package-location, stylesheet-text and package-text.
   One that does not parse keeps the XTSE0165 %PRINCIPAL-MODULE raises:
   fn:transform passes the XSLT code on (internal record of 2026-12-08, decision of 2026-12-07: XTSE0165
   everywhere). F&O 3.1 §16.3.2 (fn:transform) keeps an XSLT code when the
   XSLT processor reports one —
   spec:fn-31#func-transform (implements) “this function fails with a dynamic error, retaining the XSLT error code” —
   and keeps FOXT0003 for an error that has none:
   spec:fn-31#func-transform (cites) “fails with a static or dynamic error, and no more specific error code is available”.
   This engine's XSLT processor reports XTSE0165 for a principal module
   that does not parse, as it does for an included or imported one
   (%PARSE-MODULE), so it is the code fn:transform raises; QT3 and QT4
   fn-transform-err-9 expect the same code for an included module that
   cannot be retrieved, and no W3C case expects FOXT0003 (internal record of 2026-12-08
   s1-base-bands.txt). From internal record of 2026-11-19 (decision of 2026-11-19) until internal record of 2026-12-08 this
   door answered FOXT0003 with the XTSE0165 as its cause; until internal record of 2026-11-19
   both principal doors let the scaffold reader's SCAFFOLD-ERROR through
   (XTDE0000). The door is kept, named, as the one place the rule lives:
   every other XSLT static or dynamic error already reached fn:transform's
   caller with its own code."
  (funcall parse))

(defun %fn-transform-stylesheet (options)
  "The stylesheet OPTIONS name: (values node compiled). COMPILED is
   non-NIL only for package-name, whose library entry is compiled."
  (let ((given (remove-if-not (lambda (k) (nth-value 1 (%fn-transform-option options k)))
                              +fn-transform-stylesheet-options+)))
    (unless (= 1 (length given))
      (error "err:FOXT0002 — fn:transform: exactly one of ~{~a~^, ~} must be supplied, got ~
              ~:[none~;~:*~{~a~^, ~}~]"
             +fn-transform-stylesheet-options+ given))
    (let* ((key (first given))
           (value (%fn-transform-option options key))
           (value (if (and (consp value) (null (cdr value))) (car value) value)))
      (cond
        ((member key '("stylesheet-location" "package-location") :test #'string=)
         (let* ((href (cl-xml-vocabularies/fn::%option-string options key "fn:transform"))
                (key (cl-xml-vocabularies/fn::%override-key href))
                (mirrored (and key (cl-xml-vocabularies/fn::uri-override key))))
           (if (and (not mirrored) (archive-module-reference-p href))
               ;; a PART of a zip archive, through the handler registered for
               ;; its scheme, which reads it under the caller's trust
               ;; (internal record of 2026-11-19): until then the href merged onto the static base
               ;; as a path, FOXT0002 `no stylesheet at …/archive:/…'
               (values (or (%fn-transform-principal
                            (lambda ()
                              (%principal-module
                               (lambda () (cl-xml-vocabularies/fn::dispatch-uri-doc href)) href)))
                           (error "err:FOXT0002 — fn:transform: no stylesheet at ~a" href))
                       nil)
               (let ((path (%fn-transform-resolve href)))
                 ;; the code's own reference, read under the CALLER's trust (spec:fn-40#func-transform
                 ;; “fn:transform”: `If the stylesheet to be executed is retrieved as an external
                 ;; resource, this is subject to the trust level'): the read cell's door,
                 ;; unless the host mirrored it (DOM:*TRUST-LOCAL-FILES*; internal record of 2026-11-09)
                 (unless mirrored
                   (cl-xml-vocabularies/fn::refuse-untrusted-file path "fn:transform"))
                 (unless (probe-file path)
                   (error "err:FOXT0002 — fn:transform: no stylesheet at ~a" path))
                 (values (%fn-transform-principal (lambda () (parse-stylesheet-file path)))
                         nil)))))
        ((member key '("stylesheet-node" "package-node") :test #'string=)
         (values value nil))
        ((member key '("stylesheet-text" "package-text") :test #'string=)
         (let ((text (cl-xml-vocabularies/fn::%option-string options key "fn:transform")))
           ;; the nested compile's text asked for before it is parsed, against
           ;; the outer evaluation's ledger (internal record of 2026-11-22, internal record of 2026-11-22 R5)
           (cl-xml-vocabularies/dom:meter-ask (* 4 (length text)) "fn:transform")
           (values (%fn-transform-principal (lambda () (parse-stylesheet-text text)))
                   nil)))
        (t                                ; package-name
         (let* ((name (cl-xml-vocabularies/fn::%option-string options key "fn:transform"))
                (version (or (cl-xml-vocabularies/fn::%option-string options "package-version" "fn:transform")
                             "*"))
                (compiled (find-package-in-library name version)))
           (unless compiled
             (error "err:FOXT0002 — fn:transform: no package ~s at version ~s is available"
                    name version))
           (values nil compiled)))))))

(defun %fn-transform-processor-version (options stylesheet-node)
  "The XSLT processor's level the transformation runs at: :4.0 when the
   requested XSLT version is 4.0 or more, else the caller's
   (XEVAL::*XSLT-PROCESSOR-VERSION*). spec:fn-40#func-transform
   “fn:transform”: `If the xslt-version option is present, the requested
   XSLT version is the value of that option. Otherwise, the requested XSLT
   version is the value of the [xsl:]version attribute of the outermost
   element in the supplied stylesheet or package. The function then
   attempts to locate an XSLT processor that implements the requested XSLT
   version. If a processor that implements the requested XSLT version is
   available, then it is used.' This engine's 4.0 processor is its 4.0
   level: since decision of 2026-11-29 (internal record of 2026-12-01) the 3.0 level processes a
   version=\"4.0\" stylesheet forwards compatibly, so QT4 fn-transform-401
   and -402 (xslt-version 4.0, `() otherwise 10') ask for this. STYLESHEET-
   NODE is %FN-TRANSFORM-STYLESHEET's node (NIL for a package-name, whose
   library entry was compiled already: the caller's level)."
  (let* ((v (%fn-transform-option options "xslt-version"))
         (v (if (and (consp v) (null (cdr v))) (car v) v))
         (requested
           (cond ((integerp v) v)
                 ((cl-xml-vocabularies/xnum:xpath-decimal-p v)
                  (cl-xml-vocabularies/xnum:xpath-decimal-value v))
                 ((and stylesheet-node (nav:node-p stylesheet-node))
                  (let ((root (if (eq (nav:node-type stylesheet-node) :document)
                                  (nav:document-element stylesheet-node)
                                  stylesheet-node)))
                    (and root (eq (nav:node-type root) :element)
                         (element-declared-version root)))))))
    (if (and (realp requested) (>= requested 4))
        :4.0
        xeval::*xslt-processor-version*)))

(defun %fn-transform-params (map)
  "A map(xs:QName, item()*) of parameters as TRANSFORM's alist. A key that
   is not an xs:QName is err:FOXT0002 — F&O 3.1 §16.3.2: `A dynamic error
   is raised [err:FOXT0002] if an error is detected in the supplied
   parameters'. Under 4.0 it is err:XPTY0004: the option's value is
   `converted to this required type using the coercion rules. This will
   result in an error (typically [err:XPTY0004] …)' (spec:fn-40#options “Options”), and
   spec:fn-40#func-transform “fn:transform” says `The option parameter conventions apply to this map'.
   QT3 and QT4 fn-transform-err-18 (map{'debug': true()}) expect the two
   codes. Until 2026-10-12 such a key reached %FN-TRANSFORM-NAME and was a
   TYPE-ERROR."
  (let ((alist '()))
    (when (xm:xdm-map-p map)
      (xm:do-map (k v map)
        (unless (cl-xml-vocabularies/fn:xpath-qname-p (xt:unwrap k))
          ;; each code in its control string, so CODED-ERROR makes the
          ;; condition of its kind (internal record of 2026-12-01): XPTY0004 a type error
          (if (eq ck:*language-version* :4.0)
              (coded-error "err:XPTY0004 — fn:transform: parameter name ~s is not an xs:QName"
                           (xt:unwrap k))
              (coded-error "err:FOXT0002 — fn:transform: parameter name ~s is not an xs:QName"
                           (xt:unwrap k))))
        (push (cons (%fn-transform-name k) v) alist)))
    (nreverse alist)))

(defun %fn-transform-output-spec (options compiled)
  "The output definition the PRINCIPAL result is serialized under: the
   stylesheet's unnamed one with the serialization-params option laid
   over it. F&O 3.1 §16.3.2: `When a parameter is supplied, the
   corresponding value overrides or augments the value specified in the
   unnamed xsl:output declaration (or its default), following the same
   rules as when one xsl:output declaration overrides another with lower
   import precedence' — which is MERGE-OUTPUT-SPEC, NEW over BASE. The map
   is read as fn:serialize reads its $params (`The supplied map follows
   the same rules that apply to a map supplied as the second argument of
   fn:serialize'): %SERIALIZATION-PARAMS, PARAMETER-MAP-OUTPUT-SPEC and
   the inline character map, as SERIALIZE-ITEMS-FOR-FN does. Until
   2026-10-12 the option was checked to be a map and then ignored (QT3
   fn-transform-29/30/32/36/65/66/67/80)."
  (let* ((base (xslt-stylesheet-output-spec compiled))
         (params (cl-xml-vocabularies/fn::%serialization-params
                  (%fn-transform-option options "serialization-params")))
         (map (getf params :parameter-map)))
    (if (null map)
        base
        (let ((supplied (parameter-map-output-spec map)))
          (setf (xslt-output-spec-character-map-entries supplied)
                (getf params :character-map-entries))
          (merge-output-spec base supplied)))))

(defun %fn-transform-deliver (value format compiled &optional (spec (xslt-stylesheet-output-spec compiled)))
  "One result in the requested delivery FORMAT: a document node, its
   serialization under SPEC (the stylesheet's unnamed output definition
   unless the caller passes the principal result's), or the raw value as
   it stands."
  (cond ((string= format "serialized") (serialize-result value spec compiled))
        (t value)))

(defun %fn-transform-secondary-key (href base-output-uri)
  "A secondary result's key — `the URI of the document, as an absolute
   URI' — HREF resolved against the base output URI when there is one
   (the same resolution result delivery makes)."
  (if base-output-uri
      (fn-ns:|resolve-uri| href (cl-xml-vocabularies/fn:xdm-uri base-output-uri))
      href))

(defun %fn-transform-single (options key)
  "The single item of option KEY, or NIL."
  (let ((v (%fn-transform-option options key)))
    (if (consp v) (car v) v)))

(defun %fn-transform-check-invocation (options)
  "err:FOXT0002 for an invocation the option combinations of F&O 3.1
   §16.3.2 do not allow — `if an error is detected in the supplied
   parameters (for example if two mutually-exclusive parameters are
   supplied)': `For call-function invocation, all of the following:
   initial-function function-params' (QT3 fn-transform-err-16 names a
   function and no arguments), and `For apply-templates invocation …
   Exactly one of source-node or initial-match-selection' (err-17 gives
   both). Until 2026-10-12 the first ran the function with no arguments
   (XTDE0041) and the second took initial-match-selection.
   `Invocation details, as exactly one of the following combinations'
   names initial-mode only under `For apply-templates invocation' and
   initial-template only under `For call-template invocation', so the two
   together are mutually exclusive (QT3 fn-transform-err-6; until
   2026-10-21 initial-template won and initial-mode was dropped)."
  (flet ((present (k) (nth-value 1 (%fn-transform-option options k))))
    (cond
      ((and (present "initial-function") (not (present "function-params")))
       (error "err:FOXT0002 — fn:transform: initial-function needs function-params"))
      ((and (not (present "initial-function"))
            (present "initial-template") (present "initial-mode"))
       (error "err:FOXT0002 — fn:transform: initial-template and initial-mode ~
               are mutually exclusive (call-template vs apply-templates invocation)"))
      ((and (not (present "initial-function")) (not (present "initial-template"))
            (present "source-node") (present "initial-match-selection"))
       (error "err:FOXT0002 — fn:transform: source-node and initial-match-selection ~
               are mutually exclusive for apply-templates invocation")))))

(defun %fn-transform-global-context-item (options)
  "The global context item TRANSFORM is given: the global-context-item
   option, else `the root of the tree containing' source-node — F&O 3.1
   §16.3.2: `When source-node is supplied then the global-context-item
   (the context item for evaluating global variables) is the root of the
   tree containing the supplied node.' Until 2026-10-12 source-node itself
   was the global context item and global-context-item was read only
   without one (QT3 fn-transform-82b/c/d)."
  (multiple-value-bind (item present) (%fn-transform-option options "global-context-item")
    (if present
        (if (consp item) (car item) item)
        (let ((node (%fn-transform-single options "source-node")))
          (and node (nav:root node))))))

(defun %fn-transform-source-selection (options)
  "apply-templates invocation from source-node: F&O 3.1 §16.3.2 `for
   apply-templates invocation, the source-node acts as the
   initial-match-selection'. TRANSFORM matches its source argument — the
   global context item — when no selection is given, so the node is named
   as the selection only when the two differ (a source-node below its
   root, or an explicit global-context-item); otherwise the call is the
   one it always was, the stripped source root matched."
  (let ((node (%fn-transform-single options "source-node")))
    (unless (eq node (%fn-transform-global-context-item options))
      (list :initial-match-selection (list node)))))

(defun %fn-transform-invocation (options)
  "The entry point OPTIONS ask for, as TRANSFORM keywords — the first of
   call-function, call-template, apply-templates that applies (F&O 3.1 §16.3.2
   `The invocation method can be determined as the first of the
   following which applies'); with none, call-template of
   xsl:initial-template. An initial-mode rides along. The combination is
   checked first (%FN-TRANSFORM-CHECK-INVOCATION)."
  (%fn-transform-check-invocation options)
  (flet ((opt (k) (%fn-transform-option options k))
         (present (k) (nth-value 1 (%fn-transform-option options k))))
    (append
     (when (present "initial-mode")
       (list :initial-mode (%fn-transform-name (opt "initial-mode"))))
     (cond
       ((present "initial-function")
        (list :initial-function (%fn-transform-name (opt "initial-function"))
              :function-arguments (let ((a (opt "function-params")))
                                    (if (vectorp a) (coerce a 'list) '()))))
       ((present "initial-template")
        (list :initial-template (%fn-transform-name (opt "initial-template"))))
       ((present "initial-match-selection")
        (list :initial-match-selection (opt "initial-match-selection")))
       ((present "source-node") (%fn-transform-source-selection options))
       (t (list :initial-template "Q{http://www.w3.org/1999/XSL/Transform}initial-template"))))))

(defun %fn-transform-result-map (result secondary format compiled spec base-output-uri post)
  "The map fn:transform returns: the principal RESULT under the base
   output URI or `output', each SECONDARY result under its absolute URI,
   every value in FORMAT and passed through POST when there is one. SPEC
   is the principal result's output definition (%FN-TRANSFORM-OUTPUT-SPEC):
   serialization-params are `Serialization parameters for the principal
   result document' (F&O 3.1 §16.3.2), so a secondary result keeps the
   stylesheet's own."
  (let ((out (xm:make-map-builder)))
    (flet ((put (key value &optional (spec (xslt-stylesheet-output-spec compiled)))
             (let ((delivered (%fn-transform-deliver value format compiled spec)))
               (xm:map-builder-set-value
                out key
                (if post
                    (cl-xml-vocabularies/fn:invoke-function-item post (list key delivered))
                    delivered)))))
      (put (or base-output-uri "output") result spec)
      ;; SECONDARY is the transform's own result-documents table (href →
      ;; document), not an XDM map
      (when (hash-table-p secondary)
        (maphash (lambda (href doc)
                   (unless (string= href "")
                     (put (%fn-transform-secondary-key href base-output-uri) doc)))
                 secondary)))
    (xm:map-builder-finish out)))

(defun %fn-transform-mark-results (trusted result secondary function-result)
  "(values RESULT SECONDARY FUNCTION-RESULT) — TRANSFORM's principal result,
   its secondary results table (href → value) and its initial function's
   own result — as fn:transform hands them on: as they are when the nested
   transformation was TRUSTED; otherwise with every function item in them
   marked (FN::MARK-UNTRUSTED-FUNCTION-ITEMS), in raw delivery's sequences
   and inside maps and arrays, so a function the untrusted stylesheet
   returns runs at the strictest trust whenever the caller — or the
   post-process function — invokes it (decision of 2026-11-09, internal record of 2026-11-09). SECONDARY's
   values are replaced in place."
  (if trusted
      (values result secondary function-result)
      (flet ((mark (v) (cl-xml-vocabularies/fn::mark-untrusted-function-items v)))
        (when (hash-table-p secondary)
          (maphash (lambda (href v) (setf (gethash href secondary) (mark v))) secondary))
        (values (mark result) secondary (mark function-result)))))

(defun fn-ns:|transform| (options &aux (xeval::*xslt-functions-visible* t)
                                       (xeval::*for-expression-name* "a for expression")
                                       (caller-current-fixed-p
                                        cl-xml-vocabularies/fn::*fixed-current-value-p*)
                                       (cl-xml-vocabularies/fn::*fixed-current-value-p* nil)
                                       (xeval:*static-argument-check-suppressed* t))
  ;; the stylesheet it compiles and runs is an XSLT host again, whatever
  ;; host called fn:transform (*XSLT-FUNCTIONS-VISIBLE*), its `for' XPath's
  ;; for expression again, not a query's FLWOR (*FOR-EXPRESSION-NAME*,
  ;; decision of 2026-11-24), with XSLT's rule
  ;; for fn:current (FN::*FIXED-CURRENT-VALUE-P*) and none of an XPath or
  ;; XQuery caller's current value (2026-10-15). Its compile is made at
  ;; run time, so the static argument check is silent in it (internal record of 2026-11-05
  ;; S4): F&O makes a static error of the transformation FOXT0003 only when
  ;; no XSLT code is reported, and this engine reports one for every static
  ;; error it raises — a principal module that does not parse included
  ;; (%FN-TRANSFORM-PRINCIPAL, internal record of 2026-12-08) — and the reading that refuses nothing keeps
  ;; a certain type error the transformation's own dynamic one
  "fn:transform($options as map(*)) as map(*) — F&O 3.1 §16.3.2
   @func-transform. See the file header."
  (let ((options (if (and (consp options) (null (cdr options))) (car options) options)))
    (unless (xm:xdm-map-p options)
      (coded-error "err:XPTY0004 — fn:transform: $options must be a map"))
    (%fn-transform-check-options options)
    (%fn-transform-check-requested-properties options)
    (multiple-value-bind (stylesheet-node compiled) (%fn-transform-stylesheet options)
      (let* ((format (or (cl-xml-vocabularies/fn::%option-string options "delivery-format" "fn:transform")
                         "document"))
             (base-output-uri (cl-xml-vocabularies/fn::%option-string options "base-output-uri" "fn:transform"))
             (raw (string= format "raw"))
             ;; the 4.0 trusted option, read under the CALLER's version
             ;; (FN::NESTED-CODE-TRUSTED-P; internal record of 2026-11-09): the stylesheet above
             ;; was retrieved under the caller's trust, what it then reaches
             ;; under this one
             (trusted (cl-xml-vocabularies/fn::nested-code-trusted-p options "fn:transform")))
        (unless (member format '("document" "serialized" "raw") :test #'string=)
          (error "err:FOXT0002 — fn:transform: delivery-format ~s is not document, serialized or raw" format))
        (multiple-value-bind (result compiled-used secondary function-result)
            ;; A new transformation starts in FINAL output state even
            ;; when fn:transform is called inside a variable (XSLT 3.0
            ;; §25.2): the caller's temporary output state would make
            ;; the inner xsl:result-document XTDE1480 (transform-009).
            (let ((*temporary-output-state* nil)
                  ;; the processor the requested XSLT version locates
                  ;; (F&O 4.0's fn:transform; internal record of 2026-12-01)
                  (xeval::*xslt-processor-version*
                    (%fn-transform-processor-version options stylesheet-node))
                  ;; xsl:assert asserts only when the options ask
                  (*xsl-assertions-enabled* (%fn-transform-enable-assertions options))
                  ;; untrusted, no xsl:evaluate either (internal record of 2026-11-09)
                  (*dynamic-evaluation-enabled* (and trusted *dynamic-evaluation-enabled*))
                  (cl-xml-vocabularies/fn:*xpath-runtime*
                    (if caller-current-fixed-p
                        (let ((rt (cl-xml-vocabularies/fn::copy-xpath-runtime
                                   cl-xml-vocabularies/fn:*xpath-runtime*)))
                          (setf (cl-xml-vocabularies/fn:xpath-runtime-xslt-current-node rt) nil)
                          rt)
                        cl-xml-vocabularies/fn:*xpath-runtime*)))
              ;; the nested transformation at the trust the option gives it:
              ;; untrusted, every trust cell NIL (DOM:CALL-WITH-NESTED-CODE-TRUST)
              ;; …in the caller's try/catch context: what its globals' errors
              ;; are marked with becomes the call's (CALL-AS-NESTED-TRANSFORMATION,
              ;; internal record of 2026-12-06)
              (cl-xml-vocabularies/dom:call-with-nested-code-trust
               trusted
               (lambda ()
                (call-as-nested-transformation
                 (lambda ()
                  (apply #'transform stylesheet-node
                        (%fn-transform-global-context-item options)
                        :compiled-stylesheet compiled
                        :base-uri (%fn-transform-stylesheet-base options)
                        :template-params (%fn-transform-params (%fn-transform-option options "template-params"))
                        :tunnel-params (%fn-transform-params (%fn-transform-option options "tunnel-params"))
                        :parameters (%fn-transform-params (%fn-transform-option options "stylesheet-params"))
                        :static-parameters (%fn-transform-params (%fn-transform-option options "static-params"))
                        :base-output-uri base-output-uri
                        :result-sink (if raw (nav:make-sequence-sink) :pieces)
                        :finish (cond (raw :sequence)
                                      ((string= format "serialized") :raw)
                                      (t :document))
                        ;; THE STYLESHEET'S VERSION, not the caller's (internal record of 2026-11-06
                        ;; S6; David, 2026-10-14: the XSLT 4.0 gate is the
                        ;; stylesheet's version). TRANSFORM binds the version it
                        ;; compiles and runs under from CK:LANGUAGE-VERSION-FOR,
                        ;; whose fallback is the version IN FORCE — the caller's —
                        ;; so a version 3.0 stylesheet run from XQuery 4.0 was
                        ;; compiled and run under 4.0 (112 QT4 compiles, measured
                        ;; on the base). :3.1 is the version a stylesheet that does
                        ;; not declare 4.0 keeps; one that does selects 4.0 itself.
                        ;; The options above are read under the caller's version,
                        ;; their arguments evaluated before TRANSFORM binds it.
                        :language-version :3.1
                        (%fn-transform-invocation options)))))))
          ;; what UNTRUSTED nested code hands back, its function items
          ;; marked so the caller cannot run them later at its own trust
          ;; (decision of 2026-11-09, internal record of 2026-11-09)
          (multiple-value-setq (result secondary function-result)
            (%fn-transform-mark-results trusted result secondary function-result))
          ;; raw delivery of call-function invocation is the function's
          ;; own result (TRANSFORM's fourth value), not the items emitted
          ;; into the sink, where 1 to 5 became text (TRANSFORM's
          ;; initial-function arm keeps it for this; QT3 fn-transform-64)
          (%fn-transform-result-map (if (and raw (nth-value 1 (%fn-transform-option options "initial-function")))
                                        function-result
                                        result)
                                    secondary format compiled-used
                                    (%fn-transform-output-spec options compiled-used)
                                    base-output-uri
                                    (%fn-transform-single options "post-process")))))))
