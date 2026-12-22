;;;; functions.lisp — XPath 3.1 map function implementations.
;;;;
;;;; XPath maps are represented as hash tables.
;;;; Note: local nickname is xmap to avoid clashing with cl:map.

(in-package #:cl-xml-vocabularies/map)

(defun binary-key (k)
  "CANONICAL-KEY's form for K, an xs:hexBinary or xs:base64Binary.

   op:same-key compares them by OCTET SEQUENCE (F&O §17.1
   @binary-octet-comparison: 'both values are xs:hexBinary or
   xs:base64Binary ... op:hexBinary-equal'). Keyed on the octets as a list,
   which EQUAL compares elementwise. The case that found it (2026-09-02):
   fn:collation-key's value IS a base64Binary, and `map{collation-key(\"A\",
   $C):1}' merged with `map{collation-key(\"a\", $C):2}' under a case-blind
   $C must collide (QT3 collation-key-105/206) — the two keys were equal
   octet-for-octet and different structs.

   THE TYPE IN THE KEY IS 3.1's, AND ONLY 3.1's. spec:fn-40#func-atomic-equal “fn:atomic-equal”
   fn:atomic-equal, which IS op:same-key exposed: `Atomic items of types
   xs:hexBinary and xs:base64Binary are now mutually comparable', a change
   the draft names a backwards incompatibility. So under the 4.0 opt-in
   both types share one :BINARY key; a 3.1 map keeps them distinct
   (afl-f4, 2026-10-11). A helper of its own because the arm took
   CANONICAL-KEY into the complexity band (cc 21)."
  (cons (cond ((eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0) :binary)
              ((cl-xml-vocabularies/types:hex-binary-p k) :hex)
              (t :b64))
        (coerce (cl-xml-vocabularies/types:binary-octets k) 'list)))

(defun canonical-key (k)
  "op:same-key (F&O §17.1 @same-key-canonical-form) canonical form for hash addressing:
   numeric keys of any type addressing the same value are the SAME
   key — 4, 4.0e0 and xs:decimal(4) collide; NaN equals NaN. Typed
   wrappers unwrap. Everything else keys by its natural EQUAL
   identity. (2026-08-07: the QT3 weekday fixture looks integer
   keys up with double/decimal keys — 25 fails across
   call/contains/get/put/remove before this chokepoint.)"
  (let ((k (cl-xml-vocabularies/types:unwrap k)))
    (cond
      ((and (floatp k) (/= k k)) :nan-key)          ; NaN same-key NaN
      ((rationalp k) k)
      ((floatp k) (let ((r (rational k)))
                    (if (integerp r) r r)))
      ;; The date/time family are STRUCTS, and `equal` on a struct is
      ;; identity — so two separately built xs:duration("P1Y") values
      ;; were different keys and map:get simply never found them.
      ;;
      ;; Durations key on the (months, seconds) PAIR, which is also
      ;; what makes them equal: P0Y and P0D are the same key because
      ;; they are the same value.
      ((typep k 'dt:xpath-duration)
       (list :duration (dt:duration-total-months k) (dt:duration-total-seconds k)))
      ;; Dates and times: F&O 3.1 §17.1.1 op:same-key, verbatim — "$k1
      ;; is an instance of xs:date, xs:time, xs:dateTime, … $k2 is an
      ;; instance of [the same list] … One of the following conditions
      ;; is true: Both $k1 and $k2 have a timezone / Neither $k1 nor $k2
      ;; has a timezone / fn:deep-equal($k1, $k2)" — read with the REC's
      ;; own list structure: the timezone condition AND deep-equal. So
      ;; the key is (TYPE, has-timezone, position on the timeline), the
      ;; position being the one definition fn:deep-equal uses
      ;; (XFN:DATETIME-TO-SECONDS-WITH-IMPLICIT-TZ; two tz-less values
      ;; shift alike, so they collide iff their naive values agree).
      ;; Until 2026-09-16 the key was the LEXICAL form, so
      ;; xs:time('18:15:00-05:00') and xs:time('23:15:00Z') — one
      ;; instant, both with a timezone — were two entries and xsl:map
      ;; never raised XTDE3365 for them (XSLT30TS maps-908); a first cut
      ;; dropped the timezone condition and collapsed current-dateTime()
      ;; with its timezone-stripped twin (maps-010, the map the old
      ;; comment here remembered the corpus building). The TYPE stays in
      ;; the key — an xs:date and an xs:dateTime at one instant differ.
      ((typep k 'dt:xpath-datetime)
       (list :datetime (and (dt:dt-timezone k) t) (xfn:datetime-to-seconds-with-implicit-tz k)))
      ((typep k 'dt:xpath-date)
       (list :date (and (dt:dt-timezone k) t) (xfn:datetime-to-seconds-with-implicit-tz k)))
      ((typep k 'dt:xpath-time)
       (list :time (and (dt:dt-timezone k) t) (xfn:datetime-to-seconds-with-implicit-tz k)))
      ;; The five Gregorian types are in the SAME op:same-key list (F&O 3.1
      ;; §17.1.1: `xs:date, xs:time, xs:dateTime, xs:gYear, xs:gYearMonth,
      ;; xs:gMonth, xs:gMonthDay, or xs:gDay'), so the same key: the type,
      ;; has-timezone, and the starting instant fn:deep-equal compares
      ;; (DT:GREGORIAN-STARTING-SECONDS). Until 2026-10-08 they fell to the
      ;; last arm — struct identity — so map:get by an equal xs:gYear('2015')
      ;; found nothing (QT3 same-key-016..020).
      ((xfn::gregorian-value-p k)
       (list :gregorian (type-of k) (and (dt:dt-timezone k) t)
             (xfn:datetime-to-seconds-with-implicit-tz k)))
      ;; A QName is a TRIPLE whose identity is the (namespace, local)
      ;; PAIR — the prefix carries none. So function-name(abs#1) and
      ;; xs:QName("fn:abs") are the same key even though they are
      ;; different structs with different prefixes, and keying by
      ;; struct identity found neither.
      ((typep k 'xfn::xpath-qname)
       (list :qname (xfn::xpath-qname-namespace k)
             (xfn::xpath-qname-local-name k)))
      ;; xs:hexBinary / xs:base64Binary: by OCTET SEQUENCE, BINARY-KEY.
      ((or (cl-xml-vocabularies/types:hex-binary-p k)
           (cl-xml-vocabularies/types:base64-binary-p k))
       (binary-key k))
      (t k))))

;;; ------------------------------------------------------------------
;;; The map's hash-table test: op:same-key, with ORIGINAL keys stored.
;;;
;;; Until 2026-08-18 maps were EQUAL tables holding CANONICAL-KEY forms,
;;; so map:keys / map:for-each handed back `(:date . "2014-01-01")`
;;; conses and `(:qname ns local)` lists instead of the values that
;;; went in — `year-from-date(map:keys($m))` failed on any date-keyed
;;; map (XT-Speedo datemap4/5), and every raw GETHASH site that forgot
;;; CANONICAL-KEY missed. Now the table's TEST is same-key (equal
;;; canonical forms) and its HASH is the canonical form's, so a lookup
;;; by 4, 4.0e0 or xs:decimal(4) still meets one entry while the key
;;; stored is whatever was first put — which is what F&O says
;;; map:keys returns. A canonical form handed in as a key still works
;;; (CANONICAL-KEY is idempotent), so the existing (gethash
;;; (canonical-key k) m) sites stay correct during the transition.

(defun same-key-p (a b)
  (equal (canonical-key a) (canonical-key b)))

(defun same-key-hash (k)
  (host:equal-hash (canonical-key k)))

(host:define-hash-table-test same-key-p same-key-hash)

;; The protocol owns the representation; the key semantics are this
;; package's, installed here because they need the fn: value types.
(setf xm:*map-key-test* 'same-key-p)

(setf xm:*map-key-hash* 'same-key-hash)

(setf xm:*map-key-canonical* 'canonical-key)

(defun make-xpath-map ()
  "A fresh, empty map BUILDER under the same-key test (the XDM map
   protocol's MAKE-MAP-BUILDER, kept under this name for its callers):
   fill it with XM:MAP-BUILDER-PUT, finish it with XM:MAP-BUILDER-FINISH."
  (xm:make-map-builder))

(defun xmap:|size| (m)
  "map:size($map as map(*)) => xs:integer"
  (xm:map-size m))

(defun xmap:|keys| (m)
  "map:keys($map as map(*)) => xs:anyAtomicType*"
  (xm:map-key-list m))

(defun %require-map (m who)
  "map:contains/map:get are typed over a single map(*), not item()*
   generally — a sequence of strings, an empty sequence, a function
   item, or a sequence of SEVERAL maps all used to reach `gethash`
   directly and raise a raw, UNCAUGHT CL TYPE-ERROR (M is not a hash
   table) instead of the err:XPTY0004 F&O actually specifies. 8 gate
   cases were passing on that escape — the QT3 case expected *some*
   error and got one, just the wrong one (task_8c75f7f5, 2026-08-25;
   found by comparing raised vs. expected codes, task_b55fa495)."
  (unless (xm:xdm-map-p m)
    (coded-error "err:XPTY0004 — ~A: expected map(*), got ~S" who m))
  m)

(defun xmap:|contains| (m key)
  "map:contains($map as map(*), $key as xs:anyAtomicType) => xs:boolean"
  (%require-map m "map:contains")
  (if (xm:map-has-key-p m key) :true :false))

(defun xmap:|get| (m key &optional default)
  "map:get($map as map(*), $key as xs:anyAtomicType) => item()*

   spec:fn-40#func-map-get “map:get” (2026-10-12): `$default as item()* := ()', returned
   when $map has no entry for $key — \"if not, it returns the supplied
   $default value\". A key present with the value () still answers ().
   map:get#3 reaches here only under a 4.0 host
   (EVAL::+FN-40-SIGNATURES-ADOPTED+)."
  (%require-map m "map:get")
  (multiple-value-bind (value present-p) (xm:map-lookup m key)
    (if present-p value default)))

(defun xmap:|find| (input key)
  "map:find($input as item()*, $key as xs:anyAtomicType) => array(*)
   F&O 3.1 §17.1.4: search the input SEQUENCE and every map and
   array contained in it, at any depth, for entries with $key;
   return the found values as an array (possibly empty), in
   depth-first document order of discovery. (The previous
   implementation was a different function entirely — single-map
   lookup; QT3 map/find scored 0/12.)"
  (let ((found nil))
    (labels ((walk (item)
               (cond
                 ((xm:xdm-map-p item)
                  (xm:do-map (k v item)
                    ;; "whose key is the ·same key· as $key" — the
                    ;; STORED key is as given (not canonical), so it is
                    ;; compared by SAME-KEY-P; an EQUAL against the
                    ;; canonical form missed every date and QName key
                    (when (same-key-p k key)
                      (push v found))
                    (walk-value v)))
                 ((and (vectorp item) (not (stringp item)))
                  (loop for member across item do (walk-value member)))))
             (walk-value (v)
               (if (consp v)
                   (mapc #'walk v)
                   (walk v))))
      (dolist (item (if (consp input) input (list input)))
        (walk item)))
    (coerce (nreverse found) 'vector)))

(defun xmap:|put| (m key value)
  "map:put($map, $key, $value) => map(*)
   Returns a new map with the key/value added or replaced — its key
   object too (XM:MAP-WITH)."
  (xm:map-with m key value))

(defun xmap:|entry| (key value)
  "map:entry($key as xs:anyAtomicType, $value as item()*) => map(*)
   Returns a singleton map."
  (xm:map-from-pairs (list (cons key value))))

(defun xmap:|remove| (m keys)
  "map:remove($map, $keys as xs:anyAtomicType*) => map(*)
   Returns a new map with the specified keys removed (op:same-key)."
  (xm:map-without m (if (consp keys) keys (list keys))))

(defun %duplicates-policy (options default who)
  "The `duplicates' option of OPTIONS (a map, or a singleton sequence of
   one), or DEFAULT when absent: one of the strings use-first, use-last,
   use-any, reject, combine — or, under the F&O 4.0 opt-in, a FUNCTION
   `fn(item()*, item()*) as item()*' (spec:fn-40#func-map-build “map:build”), returned
   as a CL callable of (existing new). Anything else is err:FOJS0005.

   ONE OWNER for map:merge and map:build (afl-f4, 2026-10-11): the draft
   defines map:build as map:merge over its entries, `{ 'duplicates':
   'combine' }' by default, so the policy is read and applied in one place.
   A function is a 4.0 form only; a 3.1 map:merge keeps the 3.1 refusal.
   Under 4.0 an undescribed option is XPTY0004 — map:merge's options are
   map:build's (`The $options argument takes the same values (with the same
   meanings) as the map:build function'), one table for both
   (FN::%OPTIONS-MAP-40, X45a)."
  (cl-xml-vocabularies/fn::%options-map-40
   options (if (string= who "map:build") "map-build" "map-merge") who)
  (let* ((options (if (and (consp options) (null (cdr options))) (car options) options))
         (dup (or (and (xm:xdm-map-p options) (xm:map-lookup options "duplicates"))
                  default))
         (dup (if (consp dup) (car dup) dup)))
    (cond ((member dup '("use-first" "use-last" "use-any" "reject" "combine") :test #'equal)
           dup)
          ((and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                (or (functionp dup) (xfn::xpath-function-item-p dup)))
           (xfn:coerce-to-xpath-callback dup 2))
          (t (error "err:FOJS0005 — ~A: invalid duplicates option: ~s" who dup)))))

(defun %put-under-policy (builder k v policy who)
  "Add the entry K -> V to BUILDER under POLICY (%DUPLICATES-POLICY's
   answer). A new key is added. A duplicate: use-last replaces the entry,
   KEY OBJECT TOO (XM:MAP-BUILDER-PUT) — F&O 3.1 §17.1.2's definitive
   expression adds each later map's key with `map:put($z, $k, …)', and `all
   but the last of a set of duplicates are ignored'; until 2026-10-08 it
   kept the first key with the last value, so merging
   xs:untypedAtomic('abc') then xs:anyURI('abc') kept an untypedAtomic key
   (QT3 same-key-001, -004). use-first / use-any keep the first; reject is
   err:FOJS0003; combine concatenates; a function is called on (existing,
   new) and its result kept, cumulatively. Every policy but use-last keeps
   the first key (XM:MAP-BUILDER-SET-VALUE)."
  (multiple-value-bind (old present-p) (xm:map-builder-lookup builder k)
    (cond
      ((not present-p) (xm:map-builder-put builder k v))
      ((equal policy "use-last") (xm:map-builder-put builder k v))
      ((member policy '("use-first" "use-any") :test #'equal))
      ((equal policy "reject")
       (error "err:FOJS0003 — ~A: duplicate key ~a with duplicates=reject"
              who (cl-xml-vocabularies/fn:message-value k)))
      ((equal policy "combine")
       (xm:map-builder-set-value
        builder k (append (if (consp old) old (list old))
                          (if (consp v) v (list v)))))
      (t (xm:map-builder-set-value builder k (funcall policy old v))))))

(defun xmap:|merge| (maps &optional options)
  "map:merge($maps as map(*)*, $options as map(*)?) => map(*)
   F&O 3.1 §17.1.2. $options key 'duplicates' controls key
   collisions: use-first (the DEFAULT — the previous implementation
   was silently later-wins), use-last, use-any (we pick first),
   reject => err:FOJS0003, combine => sequence-concatenate the
   values. Unknown duplicates value => err:FOJS0005."
  (let* ((maps (cond ((null maps) nil)   ; merge(()) => empty map
                     ((consp maps) maps)
                     (t (list maps))))
         ;; the policy and its application: %DUPLICATES-POLICY and
         ;; %PUT-UNDER-POLICY, which map:build shares (afl-f4)
         (dup (%duplicates-policy options "use-first" "map:merge"))
         (result (xm:make-map-builder)))
    (dolist (m maps (xm:map-builder-finish result))
      (xm:do-map (k v m)
        (%put-under-policy result k v dup "map:merge")))))

(defun xmap:|for-each| (m fn)
  "map:for-each($map, $action as function(xs:anyAtomicType, item()*) as item()*) => item()*
   Apply $action to each key-value pair, concatenate results.
   $action arrives as a function ITEM — coerce through the same
   chokepoint as fn:sort's key (raw funcall of the struct was the
   whole QT3 map/for-each failure mode).

   Under 4.0 the action is `fn($key, $value, $pos)' (spec:fn-40#func-map-for-each “map:for-each”,
   2026-10-12): COERCE-TO-VERSIONED-CALLBACK, the position counted in
   entry order; a callback of lower arity (a map or an array as the
   action) is wrapped by the 4.0 coercion."
  (multiple-value-bind (f pos-p)
      (cl-xml-vocabularies/fn:coerce-to-versioned-callback fn 2 3)
    (let ((results '())
          (pos 0))
      ;; PUSH then NREVERSE, not (setf results (append results ...)).
      ;; The append form copied the whole accumulator once per entry —
      ;; quadratic, and invisible until something asked for a big map.
      ;; QT3's map/for-each has a 500,000-entry case: 231.7 s, which was
      ;; 63.5% of the entire verification gate, against 0.2 s to BUILD
      ;; the map it iterates. Map order is unspecified either way, so
      ;; only the cost changes.
      (xm:do-map (k v m)
        (let ((r (if pos-p (funcall f k v (incf pos)) (funcall f k v))))
          (dolist (item (if (consp r) r (when r (list r))))
            (push item results))))
      (nreverse results))))
