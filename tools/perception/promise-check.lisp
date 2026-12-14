;;;; promise-check.lisp — the PROMISE CHECK run at every landing (decision of 2026-12-13: "yes,  run the
;;;; promise check at every landing"), from the land-time shard (data/gate-shards.sexp, block
;;;; "process"; tools/land-shard.sh). Outside src/: it needs the engine loaded (to read src/ into
;;;; its own packages, and for XPath over the perception documents) and changes neither.
;;;;
;;;; A promise is made by a decision (tools/perception/decided.xml, decision of 2026-12-13) on a door of a
;;;; mapped subsystem, on the evidence the map recorded: the door's OUTSIDE CALLERS. At a landing
;;;; this reads that evidence again and says, per promise:
;;;;   KEPT      the door is still defined, its outside callers are the ones the map recorded, and
;;;;             one of them is beyond the subsystem's home (others rely on it);
;;;;   AT RISK   any of those fails, with its CAUSE:
;;;;               code      the code changed: the callers under the LAST LANDING's boundary are no
;;;;                         longer the recorded ones, or the door is gone;
;;;;               boundary  the boundary changed: the declaration (the map's seeds and members) was
;;;;                         redrawn since the last landing and the redrawing moved a caller across it,
;;;;                         or took the door out of the subsystem;
;;;;             both, when both hold.
;;;; Either way the promise stands: only a decision withdraws it (decision of 2026-12-13). THE CHECK REPORTS
;;;; AND NEVER REFUSES: an at-risk promise fails nothing (as the landing's compilation report never
;;;; fails a landing); the suite fails only on itself — a document it cannot read, a src/ tree it
;;;; cannot see, or one of its own cells.
;;;;
;;;; CALLERS by the finder's own rule (internal record of 2026-12-11's world, internal record of 2026-12-12's door rows), so the baseline the
;;;; map recorded and the reading at the landing are one instrument: every unit of src/ as
;;;; tools/crap.lisp reads it (one per definition, one per top-level form that defines nothing) is a
;;;; caller of a door when its form mentions the door's symbol, the door being the one DEFUN of
;;;; that symbol; a unit is named by its symbol (pkg::name) or NIL.
;;;; THE LAST LANDING is the merge base of HEAD with main (PROMISE_CHECK_BASE overrides it); the
;;;; maps and decided.xml are read there with git show, and in the tree.
;;;;
;;;; Beside the promises, for every map (internal record of 2026-12-13 R1, R2; decisions accepted with internal record of 2026-12-13):
;;;;   DOOR       each public or final door's outside callers now, against the map's: the landing's
;;;;              stability point;
;;;;   TWO-MAPS   a door in more than one map;
;;;;   NO-MAP     a door in a map at the last landing and in none now;
;;;;   RECORD     one line, the landing's evidence BY DOOR NAME (every public or final door's
;;;;              callers, whatever map it is in), which tools/land-shard.sh keeps outside the tree;
;;;;              STABLE-BY-NAME reads such records, so a door that moves between maps keeps its
;;;;              history.
;;;;
;;;;   (promise-check:check)            the gate's label `promise-check': (values PASS FAIL)
;;;;   (promise-check:run &key ...)     one reading, as a plist, for instruments and dry runs
;;;;   (promise-check:stable-by-name DOOR MEMBERS RECORDS)

(defpackage #:promise-check
  (:use #:cl)
  (:export #:check #:run #:judge #:stable-by-name #:doors-in-two #:doors-in-none
           #:scan-callers #:map-facts #:decided-facts #:report))

(in-package #:promise-check)

(defparameter *maps-directory* "tools/perception/"
  "Where the maps and decided.xml are, relative to the repository root.")

(defparameter +min-files+ 300
  "Fewer src/ files read than this and the scan cannot see the tree: the suite fails.")

(defun root ()
  (asdf:system-source-directory "cl-xml-vocabularies"))

(defun ensure-crap ()
  (unless (find-package "CRAP")
    (load (merge-pathnames "tools/crap.lisp" (root)))))

(defun crap (name)
  (or (find-symbol name "CRAP") (error "tools/crap.lisp has no ~a" name)))

(defun lisp-name (s)
  "S as pkg::name, each part lower-cased when it has no lower-case letter of its own (the
   finder's LISP-NAME, internal record of 2026-12-11)."
  (flet ((norm (x) (if (string= x (string-upcase x)) (string-downcase x) x)))
    (if (symbol-package s)
        (format nil "~a::~a" (norm (package-name (symbol-package s))) (norm (symbol-name s)))
        (format nil "#:~a" (norm (symbol-name s))))))

(defun words (s)
  (remove "" (uiop:split-string (or s "") :separator '(#\Space)) :test #'string=))

(defun lines (s)
  (remove "" (uiop:split-string (or s "") :separator '(#\Newline)) :test #'string=))

(defun engine (name package)
  "The engine's function NAME in PACKAGE, found when called: this file reads before the engine is
   loaded (cl-xml-vocabularies/impl)."
  (let ((s (and (find-package package) (find-symbol name package))))
    (or (and s (fboundp s) (fdefinition s))
        (error "~a::~a is not loaded: load cl-xml-vocabularies/impl first" package name))))

(defun xp (expr node)
  "EXPR, an XPath string expression, over NODE, as a Lisp string."
  (princ-to-string
   (funcall (engine "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
            expr :environment (funcall (engine "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL")
                                       :context-item node))))

(defun parse (text)
  (and text (plusp (length text))
       (funcall (engine "PARSE-XML" "CL-XML-VOCABULARIES/DOM") (coerce text '(simple-array character (*))))))

(defun map-facts (text)
  "A map's TEXT (map.rnc) as a plist: :NAME, :HOME, :SEEDS (door names), :MEMBERS (every door's
   name: the finder writes one door per member), :DOORS ((NAME VISIBILITY PROMISED CALLERS) ...)
   for each public or final door, CALLERS the outside callers the map recorded. NIL for no text."
  (let ((doc (parse text)))
    (when doc
      (list :name (xp "string(/*:map/*:subsystem/@name)" doc)
            :home (xp "string(/*:map/*:subsystem/@home)" doc)
            :seeds (words (xp "string-join(/*:map/*:subsystem/*:declared/*:seed/@name, ' ')" doc))
            :members (words (xp "string-join(/*:map/*:subsystem/*:door/@name, ' ')" doc))
            :doors (mapcar (lambda (line)
                             (destructuring-bind (name visibility promised callers)
                                 (uiop:split-string line :separator '(#\Tab))
                               (list name visibility (and (plusp (length promised)) promised)
                                     (words callers))))
                           (lines (xp "let $t := codepoints-to-string(9) return string-join(/*:map/*:subsystem/*:door[@visibility = ('public', 'final')]
                                         /concat(@name, $t, @visibility, $t, @promised, $t,
                                                 string-join(*:caller/@name, ' ')),
                                       codepoints-to-string(10))"
                                      doc)))))))

(defun decided-facts (text)
  "decided.xml's TEXT as a list, one plist per subsystem: :MAP, :STATUS, :BY, :PROMISES ((DOOR BY
   TO) ...). NIL for no text."
  (let ((doc (parse text)))
    (when doc
      (let ((promises (mapcar (lambda (line) (uiop:split-string line :separator '(#\Tab)))
                              (lines (xp "let $t := codepoints-to-string(9) return string-join(/*:decided/*:subsystem/*:promise
                                            /concat(../@map, $t, @door, $t, @by, $t, @to),
                                          codepoints-to-string(10))" doc)))))
        (mapcar (lambda (line)
                  (destructuring-bind (map status by) (words line)
                    (list :map map :status status :by by
                          :promises (loop for (m door pby to) in promises
                                          when (string= m map) collect (list door pby to)))))
                (lines (xp "string-join(/*:decided/*:subsystem/concat(@map, ' ', @status, ' ', @by),
                                        codepoints-to-string(10))" doc)))))))

(defun scan-callers (door-names &key (root (root)))
  "Every caller of each of DOOR-NAMES (pkg::name strings) in ROOT's src/, by the finder's rule:
   (values TABLE STATS). TABLE maps a door name to ((CALLER-NAME FILE) ...), sorted, or to :GONE
   when no single DEFUN of that name is read; STATS is (:files N :failed ((FILE . WHY) ...) :ms N)."
  (ensure-crap)
  (let* ((t0 (get-internal-real-time))
         (crap-root (crap "*ROOT*"))
         (units '()) (failed '()) (files 0))
    (progv (list crap-root) (list (pathname root))
      (dolist (path (funcall (crap "SOURCE-FILES") :subdir "src/"))
        (incf files)
        (multiple-value-bind (tlfs status text) (funcall (crap "READ-TLFS") path)
          (unless (eq status :ok)
            (push (cons (funcall (crap "RELATIVE-NAME") path) status) failed))
          (setf units (nconc units (funcall (crap "FILE-UNITS") tlfs
                                            (funcall (crap "RELATIVE-NAME") path) text))))))
    (let ((defun-of (make-hash-table :test 'equal)) (twice (make-hash-table :test 'equal))
          (wanted (make-hash-table :test 'equal)) (table (make-hash-table :test 'equal)))
      (dolist (n door-names) (setf (gethash n wanted) t))
      ;; the door: the one DEFUN of its name (a name defined twice is no door, as the finder has it)
      (dolist (u units)
        (let ((s (getf u :symbol)))
          (when (and s (equal (getf u :operator) "defun"))
            (let ((n (lisp-name s)))
              (when (gethash n wanted)
                (if (gethash n defun-of) (setf (gethash n twice) t) (setf (gethash n defun-of) s)))))))
      (maphash (lambda (n x) (declare (ignore x)) (remhash n defun-of)) twice)
      (dolist (n door-names) (setf (gethash n table) (if (gethash n defun-of) '() :gone)))
      (dolist (u units)
        (let ((mentioned (funcall (crap "SYMBOLS-MENTIONED") (getf u :form)))
              (self (getf u :symbol)))
          (maphash (lambda (n s)
                     (when (and (not (eq s self)) (gethash s mentioned))
                       (pushnew (list (if self (lisp-name self) (princ-to-string (getf u :name)))
                                      (getf u :file))
                                (gethash n table) :test #'equal)))
                   defun-of)))
      (maphash (lambda (n v) (unless (eq v :gone)
                               (setf (gethash n table) (sort (copy-list v) #'string< :key #'first))))
               table)
      (values table (list :files files :failed (nreverse failed)
                          :ms (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))))))

(defun outside (callers members)
  "The names of CALLERS ((NAME FILE) ...) not among MEMBERS, sorted and unique."
  (sort (remove-duplicates (loop for (n) in callers unless (member n members :test #'string=) collect n)
                           :test #'string=)
        #'string<))

(defun same-set (a b)
  (and (subsetp a b :test #'string=) (subsetp b a :test #'string=)))

(defun judge (door callers base head)
  "The promise on DOOR read again at a landing: CALLERS, the door's callers now ((NAME FILE) ...,
   or :GONE), BASE and HEAD the map's facts (MAP-FACTS) at the last landing and now (BASE NIL: the
   map is new, read as HEAD). A plist: :STATUS \"kept\" or \"at-risk\"; :CAUSES, a list of \"code\"
   and \"boundary\" (\"evidence\" when neither moved and the recorded evidence itself shows no
   caller beyond the home); :RECORDED, :UNDER-BASE, :UNDER-HEAD the outside callers recorded and
   now under each boundary; :BEYOND-HOME; :REDRAWN (the boundary changed at all); :WHY."
  (let* ((base (or base head))
         (recorded (fourth (or (find door (getf base :doors) :key #'first :test #'string=)
                               (find door (getf head :doors) :key #'first :test #'string=))))
         (gone (eq callers :gone))
         (under-base (if gone '() (outside callers (getf base :members))))
         (under-head (if gone '() (outside callers (getf head :members))))
         (redrawn (not (and (same-set (getf base :seeds) (getf head :seeds))
                            (same-set (getf base :members) (getf head :members)))))
         (left (not (member door (getf head :members) :test #'string=)))
         (code (or gone (not (same-set under-base recorded))))
         (boundary (and redrawn (or left (not (same-set under-head under-base)))))
         (home (concatenate 'string (getf head :home) "/"))
         (beyond (and (not gone)
                      (some (lambda (c) (and (member (first c) under-head :test #'string=)
                                             (not (uiop:string-prefix-p home (second c)))))
                            callers)
                      t))
         (kept (and (not code) (not boundary) beyond))
         (why '()))
    (when gone (push "the door is no longer one DEFUN in src/" why))
    (when (and code (not gone))
      (push (format nil "its outside callers under the last landing's boundary are ~{~a~^ ~} where the map recorded ~{~a~^ ~}"
                    under-base recorded)
            why))
    (when boundary
      (push (if left
                "the boundary was redrawn and the door left the subsystem"
                (format nil "the boundary was redrawn and its outside callers became ~{~a~^ ~}" under-head))
            why))
    (when (and redrawn (not boundary))
      (push "the boundary was redrawn without moving this door's callers" why))
    (unless (or gone beyond) (push "no outside caller beyond its home" why))
    (list :door door :status (if kept "kept" "at-risk")
          :causes (append (and code '("code")) (and boundary '("boundary"))
                          (and (not kept) (not code) (not boundary) '("evidence")))
          :recorded recorded :under-base under-base :under-head under-head
          :beyond-home beyond :redrawn redrawn
          :why (format nil "~{~a~^; ~}" (or (nreverse why) (list "its outside callers as the map recorded them, one beyond its home"))))))

(defun doors-in-two (maps)
  "MAPS ((KEY . FACTS) ...): ((DOOR KEY KEY ...) ...) for each door a member of more than one."
  (let ((by (make-hash-table :test 'equal)) (order '()))
    (loop for (key . facts) in maps
          do (dolist (d (getf facts :members))
               (unless (gethash d by) (push d order))
               (pushnew key (gethash d by) :test #'string=)))
    (loop for d in (nreverse order)
          for keys = (gethash d by)
          when (cdr keys) collect (cons d (sort (copy-list keys) #'string<)))))

(defun doors-in-none (base-maps head-maps)
  "((DOOR . BASE-KEY) ...): each door a member of a map at the last landing (BASE-MAPS) and of no
   map now (HEAD-MAPS); both ((KEY . FACTS) ...)."
  (let ((now (make-hash-table :test 'equal)) (out '()))
    (loop for (nil . facts) in head-maps do (dolist (d (getf facts :members)) (setf (gethash d now) t)))
    (loop for (key . facts) in base-maps
          do (dolist (d (getf facts :members))
               (unless (or (gethash d now) (assoc d out :test #'string=))
                 (push (cons d key) out))))
    (nreverse out)))

(defun stable-by-name (door members records)
  "How many landings, counting back from the latest, DOOR's outside callers (against MEMBERS, the
   boundary it is judged by NOW) have been the same, by the door's NAME: RECORDS are the landings'
   evidence, oldest first, each ((DOOR-NAME CALLER-NAME ...) ...) — every caller, whatever map the
   door was in then — so a door that moved between maps keeps its history (internal record of 2026-12-13 R1). A landing
   whose record lacks the door ends the count. 0 when the latest lacks it."
  (let ((points (mapcar (lambda (r) (let ((e (assoc door r :test #'string=)))
                                      (and e (outside (mapcar #'list (cdr e)) members))))
                        records))
        (n 0))
    (let ((now (car (last points))))
      (when (assoc door (car (last records)) :test #'string=)
        (loop for p in (reverse points)
              for r in (reverse records)
              while (and (assoc door r :test #'string=) (same-set p now))
              do (incf n))))
    n))

(defun git (root &rest args)
  "git ARGS in ROOT: its output trimmed, or NIL when git fails."
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" (namestring root) args)
                        :output :string :error-output nil :ignore-error-status t)
    (declare (ignore err))
    (and (eql code 0) (string-trim '(#\Newline #\Space) out))))

(defun last-landing (root)
  "The commit the last landing left: PROMISE_CHECK_BASE, else the merge base of HEAD with main,
   else HEAD (nothing to compare: every boundary reads unchanged)."
  (or (let ((e (uiop:getenv "PROMISE_CHECK_BASE"))) (and e (plusp (length e)) (git root "rev-parse" "--verify" e)))
      (git root "merge-base" "HEAD" "main")
      (git root "rev-parse" "HEAD")))

(defun run (&key (root (root)) base head-decided base-decided head-maps base-maps (scan-root root))
  "One reading at a landing, as a plist. The documents are read from ROOT's tree (now) and from
   BASE (default LAST-LANDING) with git show; any of HEAD-DECIDED, BASE-DECIDED (texts) and
   HEAD-MAPS, BASE-MAPS (((KEY . TEXT) ...)) given replaces what is read — a dry run's copies.
   SCAN-ROOT is the tree whose src/ is read for callers. Keys of the plist: :BASE, :PROMISES (JUDGE's
   plists, each with :MAP and :PROMISED-BY), :DOORS ((KEY DOOR RECORDED NOW) ...), :TWO, :NONE,
   :STATUS ((KEY BASE-STATUS HEAD-STATUS) ...), :RECORD, :SCAN (SCAN-CALLERS' stats), :PROBLEMS."
  (let* ((root (pathname root))
         (base (or base (last-landing root)))
         (dir *maps-directory*)
         (problems '())
         (head-decided (decided-facts (or head-decided
                                          (let ((p (merge-pathnames (concatenate 'string dir "decided.xml") root)))
                                            (and (probe-file p) (uiop:read-file-string p))))))
         (base-decided (decided-facts (or base-decided
                                          (git root "show" (format nil "~a:~adecided.xml" base dir)))))
         (keys (mapcar (lambda (e) (getf e :map)) head-decided))
         (head (mapcar (lambda (k)
                         (cons k (map-facts (or (cdr (assoc k head-maps :test #'string=))
                                                (let ((p (merge-pathnames (format nil "~a~a.map.xml" dir k) root)))
                                                  (and (probe-file p) (uiop:read-file-string p)))))))
                       keys))
         (old (mapcar (lambda (k)
                        (cons k (map-facts (or (cdr (assoc k base-maps :test #'string=))
                                               (git root "show" (format nil "~a:~a~a.map.xml" base dir k))))))
                      (union keys (mapcar (lambda (e) (getf e :map)) base-decided) :test #'string=))))
    (unless head-decided (push "tools/perception/decided.xml is missing or names no subsystem" problems))
    (loop for (k . f) in head unless f do (push (format nil "no map for ~a" k) problems))
    (let* ((names (remove-duplicates
                   (append (loop for (nil . f) in head append (mapcar #'first (getf f :doors)))
                           (loop for e in head-decided append (mapcar #'first (getf e :promises))))
                   :test #'string= :from-end t)))
      (multiple-value-bind (table stats) (scan-callers names :root scan-root)
        ;; a file whose package this image has not loaded reads short (its units up to there): a
        ;; caller in its unread part is not seen, which REPORT says; too few files read whole and
        ;; the check cannot see the tree
        (when (< (- (getf stats :files) (length (getf stats :failed))) +min-files+)
          (push (format nil "the scan read ~d src/ files whole (fewer than ~d)"
                        (- (getf stats :files) (length (getf stats :failed))) +min-files+)
                problems))
        (list :base base :scan stats :problems (nreverse problems)
              :promises (loop for e in head-decided
                              append (loop for (door by) in (getf e :promises)
                                           collect (list* :map (getf e :map) :promised-by by
                                                          (judge door (gethash door table)
                                                                 (cdr (assoc (getf e :map) old :test #'string=))
                                                                 (cdr (assoc (getf e :map) head :test #'string=))))))
              :doors (loop for (k . f) in head
                           append (loop for (door nil nil recorded) in (getf f :doors)
                                        for c = (gethash door table)
                                        collect (list k door recorded
                                                      (if (eq c :gone) :gone (outside c (getf f :members))))))
              :two (doors-in-two (remove nil head :key #'cdr))
              :none (doors-in-none (remove nil old :key #'cdr) (remove nil head :key #'cdr))
              :status (loop for e in head-decided
                            for b = (find (getf e :map) base-decided :key (lambda (x) (getf x :map)) :test #'string=)
                            collect (list (getf e :map) (and b (getf b :status)) (getf e :status)))
              :record (loop for n in names
                            for c = (gethash n table)
                            ;; a door gone from src/ is left out: its history ends there
                            unless (eq c :gone) collect (cons n (mapcar #'first c))))))))

(defun report (result &key (stream *standard-output*) (record t))
  "RESULT (RUN's plist) as lines: each begins `PROMISE ', `DOOR ', `STATUS ', `TWO-MAPS ' or
   `NO-MAP ' after the suite's indent, so tools/land-shard.sh can pass them on; then, with RECORD,
   one `PROMISE-CHECK RECORD ' line holding the landing's evidence by door name."
  (dolist (p (getf result :promises))
    (format stream "~&  PROMISE ~a ~a~@[ cause ~{~a~^+~}~] (map ~a, promised by decision ~a): ~a~%"
            (getf p :door) (getf p :status) (getf p :causes) (getf p :map) (getf p :promised-by) (getf p :why)))
  (loop for (k door recorded now) in (getf result :doors)
        do (format stream "~&  DOOR ~a ~a ~a~%" k door
                   (cond ((eq now :gone) "gone from src/")
                         ((same-set now recorded) (format nil "same ~d outside callers as the map" (length now)))
                         (t (format nil "changed: outside callers now ~{~a~^ ~}; the map recorded ~{~a~^ ~}" now recorded)))))
  (loop for (k b h) in (getf result :status)
        unless (equal b h)
          do (format stream "~&  STATUS ~a ~a -> ~a (a decision; no promise is touched by it)~%" k (or b "none") h))
  (loop for (door . keys) in (getf result :two)
        do (format stream "~&  TWO-MAPS ~a in ~{~a~^ and ~}~%" door keys))
  (loop for (door . key) in (getf result :none)
        do (format stream "~&  NO-MAP ~a was in ~a at the last landing, in no map now~%" door key))
  (let ((failed (getf (getf result :scan) :failed)))
    (when failed
      (format stream "~&  UNREAD ~d src/ file~:p read short (a package this image has not loaded); a caller in the unread part is not seen: ~{~a~^ ~}~%"
              (length failed) (mapcar #'car failed))))
  (when record
    (let ((*print-pretty* nil) (*print-readably* nil))
      (format stream "~&PROMISE-CHECK RECORD ~s~%"
              (list :base (getf result :base) :doors (getf result :record))))))

(defun cells ()
  "The check's own cells, on facts made here: ((NAME EXPECTED ACTUAL) ...). A promised door D of
   map M (home src/e), its recorded outside callers e::x (in src/e) and x::y (in src/x)."
  (let* ((base (list :name "m" :home "src/e" :seeds '("e::d") :members '("e::d" "e::m")
                     :doors '(("e::d" "final" "decision of 2026-11-06" ("e::x" "x::y")))))
         (callers '(("e::m" "src/e/a.lisp") ("e::x" "src/e/a.lisp") ("x::y" "src/x/b.lisp")))
         (redrawn (list :name "m" :home "src/e" :seeds '("e::d" "e::x") :members '("e::d" "e::m" "e::x")
                        :doors '(("e::d" "final" "decision of 2026-11-06" ("x::y")))))
         (narrow (list :name "m" :home "src/e" :seeds '("e::d") :members '("e::d" "e::m" "e::n")
                       :doors '(("e::d" "final" "decision of 2026-11-06" ("e::x" "x::y")))))
         (left (list :name "m" :home "src/e" :seeds '("e::m") :members '("e::m")
                     :doors '()))
         (st (lambda (j) (list (getf j :status) (getf j :causes)))))
    (list
     (list "unchanged: kept, no cause" '("kept" nil) (funcall st (judge "e::d" callers base base)))
     (list "a caller added in the code: at risk, the code"
           '("at-risk" ("code"))
           (funcall st (judge "e::d" (append callers '(("x::z" "src/x/c.lisp"))) base base)))
     (list "a caller gone from the code: at risk, the code"
           '("at-risk" ("code"))
           (funcall st (judge "e::d" (remove "x::y" callers :key #'first :test #'string=) base base)))
     (list "the door gone from src/: at risk, the code" '("at-risk" ("code")) (funcall st (judge "e::d" :gone base base)))
     (list "the boundary redrawn round a caller: at risk, the boundary"
           '("at-risk" ("boundary")) (funcall st (judge "e::d" callers base redrawn)))
     (list "the boundary redrawn away from this door's callers: kept, redrawn"
           '("kept" nil t) (let ((j (judge "e::d" callers base narrow))) (append (funcall st j) (list (getf j :redrawn)))))
     (list "the door taken out of the subsystem: at risk, the boundary"
           '("at-risk" ("boundary")) (funcall st (judge "e::d" callers base left)))
     (list "both at once: at risk, the code and the boundary"
           '("at-risk" ("code" "boundary"))
           (funcall st (judge "e::d" (append callers '(("x::z" "src/x/c.lisp"))) base redrawn)))
     (list "no caller beyond the home: at risk"
           "at-risk" (getf (judge "e::d" (remove "x::y" callers :key #'first :test #'string=)
                                  (list* :doors '(("e::d" "final" "decision of 2026-11-06" ("e::x"))) base)
                                  (list* :doors '(("e::d" "final" "decision of 2026-11-06" ("e::x"))) base))
                           :status))
     ;; internal record of 2026-12-13 R1: evidence by name, across a move between maps
     (list "a door moved between maps keeps its stable count by name"
           3 (stable-by-name "e::d" '("e::d" "e::m")
                             '((("e::d" "e::m" "x::y")) (("e::d" "e::m" "x::y")) (("e::d" "e::m" "x::y")))))
     (list "a changed caller ends the count" 1
           (stable-by-name "e::d" '("e::d") '((("e::d" "x::y")) (("e::d" "x::y" "x::z")))))
     (list "a landing without the door ends the count" 1
           (stable-by-name "e::d" '("e::d") '((("e::d" "x::y")) (("q::q")) (("e::d" "x::y")))))
     ;; internal record of 2026-12-13 R2: a door in two subsystems, or in none
     (list "a door in two maps is reported" '(("e::d" "a" "b"))
           (doors-in-two (list (cons "a" (list :members '("e::d" "e::m"))) (cons "b" (list :members '("e::d"))))))
     (list "a door that left every map is reported" '(("e::m" . "a"))
           (doors-in-none (list (cons "a" (list :members '("e::d" "e::m"))))
                          (list (cons "a" (list :members '("e::d"))) (cons "b" (list :members '("e::q"))))))
     (list "disjoint maps report nothing" nil
           (doors-in-two (list (cons "a" (list :members '("e::d"))) (cons "b" (list :members '("e::q")))))))))

(defun check (&key (stream *standard-output*))
  "The gate's label `promise-check' (decision of 2026-12-13), run once at landing in the land-time shard:
   (values PASS FAIL). Its cells first (CELLS), each a pass or a fail; then one reading (RUN) of
   this tree against the last landing, REPORTED: an at-risk promise, a changed door, a door in two
   maps or in none is a line, never a failure (the check reports and never refuses). It FAILS only
   on itself: a cell, the documents unreadable, a src/ tree it cannot see, or an error."
  (let ((pass 0) (fail 0) (t0 (get-internal-real-time)))
    (loop for (name expected actual) in (cells)
          do (if (equal expected actual)
                 (incf pass)
                 (progn (incf fail)
                        (format stream "~&  promise-check: CELL FAILED ~a: expected ~s, got ~s~%" name expected actual))))
    (handler-case
        (let ((result (run)))
          (if (getf result :problems)
              (dolist (p (getf result :problems))
                (incf fail)
                (format stream "~&  promise-check: ~a~%" p))
              (incf pass))
          (report result :stream stream)
          (format stream "~&  promise-check: ~d promise~:p, ~d kept, ~d at risk; ~d door~:p read against the last landing ~a; ~
                          ~d src/ files scanned in ~,1fs~%"
                  (length (getf result :promises))
                  (count "kept" (getf result :promises) :key (lambda (p) (getf p :status)) :test #'string=)
                  (count "at-risk" (getf result :promises) :key (lambda (p) (getf p :status)) :test #'string=)
                  (length (getf result :doors)) (subseq (getf result :base) 0 (min 9 (length (getf result :base))))
                  (getf (getf result :scan) :files) (/ (getf (getf result :scan) :ms) 1000.0)))
      (error (e)
        (incf fail)
        (format stream "~&  promise-check: the reading failed: ~a~%" e)))
    (format stream "~&  promise-check: ~,1fs~%" (/ (- (get-internal-real-time) t0) internal-time-units-per-second))
    (values pass fail)))
