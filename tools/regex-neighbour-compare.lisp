;;;; regex-neighbour-compare.lisp — heddle against cl-regex-kit, the CL
;;;; neighbour in the same niche (Thompson NFA + Pike VM), on speed, bytes,
;;;; the shared string subset, and the lexer.
;;;;
;;;; David 2026-09-15: "we should have a look at cl-regex-kit to compare and
;;;; benchmark". Narrative heddle-vs-cl-regex-kit-2026-09; results in
;;;; docs/regex-engine-scope.md, "The neighbour".
;;;;
;;;; cl-regex-kit is NOT a dependency and is never put in local-projects — a
;;;; shared image must not find it. Clone it and its five same-org
;;;; dependencies beside each other (all github.com/nerima-lisp/…:
;;;; cl-regex-kit, cl-concurrent-kit, cl-parser-kit, cl-boundary-kit,
;;;; cl-date-kit, cl-host-kit; measured at cl-regex-kit 7ba8b7a, 2026-09-05)
;;;; and run, cold:
;;;;
;;;;   sbcl --dynamic-space-size 3072 --control-stack-size 64 --non-interactive \
;;;;        --eval '(require :sb-posix)' \
;;;;        --load tools/regex-neighbour-compare.lisp \
;;;;        --eval '(regex-neighbour-compare:run "/path/to/clones/")'
;;;;
;;;; THREE COMPARISONS, each judged the way the arc judged heddle itself:
;;;;
;;;; 1. SPEED and BYTES on the regex-backend-bench shapes — anchored match-p
;;;;    (heddle: the lazy DFA), unanchored search, grouped scan — with :pcre2
;;;;    in the third column, plus the pathological `^(?:a+)+$` (both engines
;;;;    are linear; the number shows what linear costs each).
;;;; 2. A DIFFERENTIAL on the shared string subset — groups-probe's generator
;;;;    (XPath syntax that is also Rust syntax), :pcre2 = :ppcre as the
;;;;    arbiter, heddle :thompson alongside. FIRST match (span + groups) and
;;;;    ALL matches are tallied apart: cl-regex-kit's iteration is Rust's,
;;;;    which drops an empty match adjacent to the previous one BY DESIGN, so
;;;;    only the first-match count is about correctness. First-match
;;;;    disagreements are classified by shape; "later start" is a leftmost
;;;;    match lost.
;;;; 3. THE LEXER — the 12-token XPath grammar, maximal munch. cl-regex-kit
;;;;    has no NFA entry anchored AT a position (`scan-at` scans FROM it, and
;;;;    a start-filtered scan-at lexes wrongly), so its column uses `\G`,
;;;;    which runs on its advanced backtracker and scans the rest of the
;;;;    subject on every miss; the number is that cost, stated.
;;;;
;;;; The MINIMAL CELLS at the end are the defect this run found, reduced:
;;;; when a trailing star's next iteration consumes and then dies,
;;;; cl-regex-kit drops the accept it already had — `(?:ab)*` on "ac" gives
;;;; (1 . 1), `(?:dc)*` on "dcdb" gives (3 . 3) — where PCRE, Perl and Rust's
;;;; own rule give (0 . 0) and (0 . 2).

(defpackage #:regex-neighbour-compare
  (:use #:cl)
  (:export #:run))
(in-package #:regex-neighbour-compare)

(defvar *kit* nil "The CL-REGEX-KIT package, once loaded.")
(defvar *re* nil "The HEDDLE package.")

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun load-neighbour (clones)
  (dolist (d '("cl-regex-kit/" "cl-concurrent-kit/" "cl-parser-kit/" "cl-boundary-kit/" "cl-date-kit/" "cl-host-kit/"))
    (push (merge-pathnames d clones) asdf:*central-registry*))
  (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
    (load-without-reload:load-without-reload "cl-regex-kit")
    (load-without-reload:load-without-reload :cl-xml-vocabularies/impl))
  (setf *kit* (find-package "CL-REGEX-KIT")
        *re* (find-package "HEDDLE")))

(defun kit (name &rest args) (apply (symbol-function (find-symbol name *kit*)) args))
(defun re (name &rest args) (apply (symbol-function (find-symbol name *re*)) args))
(defun kit-fn (name) (symbol-function (find-symbol name *kit*)))
(defun re-fn (name) (symbol-function (find-symbol name *re*)))
;;; The timed lambdas call FUNCTION OBJECTS resolved once: a FIND-SYMBOL per
;;; call put ~30 ns on every column (heddle's date match-p read 74 ns through
;;; it, 43 ns called directly) — equal across columns, but not the engine.

(defun best-ns (thunk &key (n 20000) (reps 5))
  (dotimes (i 2000) (funcall thunk))
  (let ((best most-positive-fixnum))
    (dotimes (k reps)
      (let ((t0 (get-internal-real-time)))
        (dotimes (i n) (funcall thunk))
        (setf best (min best (- (get-internal-real-time) t0)))))
    (/ (* 1d9 (/ best internal-time-units-per-second)) n)))

(defun kit-first (r s)
  "cl-regex-kit's first match as (span groups), or NIL."
  (let ((m (kit "SCAN" r s)))
    (and m (list (cons (kit "MATCH-START" m) (kit "MATCH-END" m))
                 (coerce (subseq (funcall (symbol-function (find-symbol "MATCH-RESULT-GROUPS" *kit*)) m) 1) 'list)))))

(defun kit-all (r s)
  (mapcar (lambda (m) (list (cons (kit "MATCH-START" m) (kit "MATCH-END" m))
                            (coerce (subseq (funcall (symbol-function (find-symbol "MATCH-RESULT-GROUPS" *kit*)) m) 1) 'list)))
          (kit "ALL-MATCHES" r s)))

(defun our-first (c s)
  (let ((m (re "XPATH-REGEX-SCAN" c s)))
    (and m (list (cons (re "MATCH-RESULT-START" m) (re "MATCH-RESULT-END" m))
                 (coerce (subseq (re "MATCH-RESULT-GROUPS" m) 1) 'list)))))

(defun our-all (c s)
  (mapcar (lambda (m) (list (cons (re "MATCH-RESULT-START" m) (re "MATCH-RESULT-END" m))
                            (coerce (subseq (re "MATCH-RESULT-GROUPS" m) 1) 'list)))
          (re "XPATH-REGEX-SCAN-ALL" c s)))

(defun compile-ours (backend p) (re "COMPILE-XPATH-REGEX-WITH-BACKEND" backend p))

;;; ---------------------------------------------------------------- 1. speed

(defun bench ()
  (format t "~&=== 1. speed: cl-regex-kit vs heddle (:thompson) vs :ppcre, ns/call best-of-5 x 20,000 ===~%")
  (format t "~&~%-- match-p, anchored group-free (heddle takes the lazy DFA) --~%~24a ~10a ~10a ~10a~%" "input" "kit" "heddle" "ppcre")
  (dolist (case '(("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$" "2026-08-20") ("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$" "not-a-date")
                  ("^(?:[-+]?[0-9]+)$" "12345") ("^(?:[A-Za-z_][A-Za-z0-9_.-]*)$" "element-name") ("^(?:true|false)$" "false")))
    (destructuring-bind (p s) case
      (let ((k (kit "COMPILE-REGEX" p)) (h (compile-ours :thompson p)) (pc (compile-ours :ppcre p))
            (kit-match (kit-fn "IS-MATCH-P")) (match (re-fn "XPATH-REGEX-MATCH-P")))
        (format t "~&~24a ~7,1f ns ~7,1f ns ~7,1f ns~%" s (best-ns (lambda () (funcall kit-match k s)))
                (best-ns (lambda () (funcall match h s))) (best-ns (lambda () (funcall match pc s)))))))
  (format t "~&~%-- unanchored search, group-free --~%")
  (dolist (case '(("[0-9]+" "abc 42 def") ("needle" "a needle here") ("[a-z]+@[a-z]+\\.com" "mail bob@example.com now")))
    (destructuring-bind (p s) case
      (let ((k (kit "COMPILE-REGEX" p)) (h (compile-ours :thompson p)) (pc (compile-ours :ppcre p))
            (kit-scan (kit-fn "SCAN")) (scan (re-fn "XPATH-REGEX-SCAN")))
        (format t "~&~24a ~7,1f ns ~7,1f ns ~7,1f ns~%" s (best-ns (lambda () (funcall kit-scan k s)))
                (best-ns (lambda () (funcall scan h s))) (best-ns (lambda () (funcall scan pc s)))))))
  (format t "~&~%-- grouped scan (first match + groups) --~%")
  (dolist (case '(("^([0-9]{4})-([0-9]{2})-([0-9]{2})$" "2026-08-20") ("^([A-Za-z_][A-Za-z0-9_.-]*):([A-Za-z_][A-Za-z0-9_.-]*)$" "xsl:template")
                  ("^(-?)([0-9]+)(?:\\.([0-9]+))?$" "-12.50") ("^(a|ab)(c|bcd)(d*)$" "abcd") ("([0-9]+)-([0-9]+)" "x 12-34 y")))
    (destructuring-bind (p s) case
      (let ((k (kit "COMPILE-REGEX" p)) (h (compile-ours :thompson p)) (pc (compile-ours :ppcre p))
            (kit-scan (kit-fn "SCAN")) (scan (re-fn "XPATH-REGEX-SCAN")))
        (format t "~&~24a ~7,1f ns ~7,1f ns ~7,1f ns  agree ~a~%" s (best-ns (lambda () (funcall kit-scan k s)))
                (best-ns (lambda () (funcall scan h s))) (best-ns (lambda () (funcall scan pc s)))
                (equal (kit-first k s) (our-first h s))))))
  (format t "~&~%-- pathological ^(?:a+)+$ on a^N b, microseconds per call --~%")
  (dolist (n '(20 26 30))
    (let ((s (concatenate 'string (make-string n :initial-element #\a) "b"))
          (k (kit "COMPILE-REGEX" "^(?:a+)+$")) (h (compile-ours :thompson "^(?:a+)+$"))
          (kit-match (kit-fn "IS-MATCH-P")) (match (re-fn "XPATH-REGEX-MATCH-P")))
      (format t "~&N=~d  kit ~,2f us  heddle ~,2f us~%" n (/ (best-ns (lambda () (funcall kit-match k s)) :n 200 :reps 3) 1d3)
              (/ (best-ns (lambda () (funcall match h s)) :n 200 :reps 3) 1d3))))
  (format t "~&~%-- bytes consed per grouped scan of the date --~%")
  (let ((k (kit "COMPILE-REGEX" "^([0-9]{4})-([0-9]{2})-([0-9]{2})$")) (h (compile-ours :thompson "^([0-9]{4})-([0-9]{2})-([0-9]{2})$")))
    (flet ((bytes (f) (dotimes (i 500) (funcall f)) (sb-ext:gc :full t)
             (let ((b0 (sb-ext:get-bytes-consed))) (dotimes (i 20000) (funcall f)) (/ (- (sb-ext:get-bytes-consed) b0) 20000.0))))
      (format t "~&kit ~,1f B  heddle ~,1f B~%" (bytes (lambda () (kit "SCAN" k "2026-08-20"))) (bytes (lambda () (re "XPATH-REGEX-SCAN" h "2026-08-20")))))))

;;; ---------------------------------------------------------------- 2. the differential

(defvar *state*)
(defun r (k) (random k *state*))

(defun gen (d)
  "(values pattern zone-p): groups-probe's generator — XPath syntax that is
   also Rust syntax. ZONE is F&O 5.6.1.3's implementation-dependent capture."
  (if (or (zerop d) (< (r 10) 3))
      (values (string (char "abcd" (r 4))) nil nil nil nil)
      (flet ((sub () (multiple-value-list (gen (1- d)))))
        (case (r 7)
          ((0 1) (destructuring-bind (a an ag ar az) (sub)
                   (destructuring-bind (b bn bg br bz) (sub)
                     (values (concatenate 'string a b) (and an bn) (or ag bg) (or ar br) (or az bz)))))
          (2 (destructuring-bind (a an ag ar az) (sub)
               (destructuring-bind (b bn bg br bz) (sub)
                 (values (format nil "(?:~a|~a)" a b) (or an bn) (or ag bg) (or ar br) (or az bz)))))
          ((3 4) (destructuring-bind (a an ag ar az) (sub) (declare (ignore ag)) (values (format nil "(~a)" a) an t ar az)))
          (5 (destructuring-bind (a an ag ar az) (sub) (values (format nil "(?:~a)?" a) t ag t (or az (and ag (or an ar))))))
          (t (destructuring-bind (a an ag ar az) (sub)
               (let ((q (nth (r 4) '("*" "+" "*?" "{2,}"))))
                 (values (format nil "(?:~a)~a" a q) (or an (member q '("*" "*?") :test #'string=)) ag t
                         (or az (and ag (or an ar)))))))))))

(defun judged (backend p s)
  (handler-case (sb-ext:with-timeout 2 (our-all (compile-ours backend p) s))
    (sb-ext:timeout () :timeout) (storage-condition () :stack) (error () :error)))

(defun differential (n seed)
  (format t "~&~%=== 2. differential on the shared string subset, seed ~d ===~%" seed)
  (setf *state* (sb-ext:seed-random-state seed))
  (let ((cells 0) (judged 0) (split 0) (zone 0) (kit-first 0) (kit-first-zone 0) (kit-all 0) (heddle 0)
        (later 0) (same 0) (earlier 0) (missed 0) (extra 0) (examples '()))
    (dotimes (i n)
      (multiple-value-bind (p nullable has-group has-rep zone-p) (gen 4)
        (declare (ignore nullable has-group has-rep))
        (let* ((s (let ((str (make-string (r 7)))) (dotimes (j (length str) str) (setf (char str j) (char "abcd" (r 4))))))
               (pc (judged :ppcre p s)) (pp (judged :ppcre p s)))
          (incf cells)
          (cond ((or (keywordp pc) (keywordp pp)) nil)
                ((not (equal pc pp)) (incf split))
                (t (incf judged) (when zone-p (incf zone))
                   (let ((k (handler-case (kit-all (kit "COMPILE-REGEX" p) s) (error () :error)))
                         (h (judged :thompson p s)))
                     (unless (equal h pc) (incf heddle))
                     (unless (equal k pc) (incf kit-all))
                     (let ((ks (and (listp k) (first k))) (ps (first pc)))
                       (unless (equal ks ps)
                         (if zone-p
                             (incf kit-first-zone)
                             (progn
                               (incf kit-first)
                               (cond ((null ps) (incf extra)) ((null ks) (incf missed))
                                     ((> (car (first ks)) (car (first ps))) (incf later))
                                     ((= (car (first ks)) (car (first ps))) (incf same))
                                     (t (incf earlier)))
                               (when (< (length examples) 6) (push (list p s :ppcre ps :kit ks) examples))))))))))))
    (format t "~&cells ~d, judged ~d (zone ~d), reference/ppcre split ~d~%" cells judged zone split)
    (format t "  heddle :thompson ALL matches wrong: ~d~%" heddle)
    (format t "  cl-regex-kit FIRST match wrong outside the zone: ~d (later start ~d, same start ~d, earlier ~d, missed ~d, extra ~d); in the zone ~d~%"
            kit-first later same earlier missed extra kit-first-zone)
    (format t "  cl-regex-kit ALL matches differ: ~d (Rust's iteration rule is by design; not a correctness count)~%" kit-all)
    (dolist (e (nreverse examples)) (format t "    ~s~%" e))))

;;; ---------------------------------------------------------------- 3. the lexer

(defun lexer ()
  (format t "~&~%=== 3. the lexer: 12 XPath tokens, maximal munch (tools/lexer-bench.lisp's corpus) ===~%")
  (load (merge-pathnames "tools/lexer-bench.lisp" (asdf:system-source-directory :cl-xml-vocabularies)))
  (let* ((lb (find-package "LEXER-BENCH"))
         (tokens (symbol-value (find-symbol "*TOKENS*" lb)))
         (codes (mapcar (lambda (p) (kit "COMPILE-REGEX" (format nil "\\G(?:~a)" (cdr p)))) tokens)))
    (flet ((lex-kit-g (text)
             (let ((len (length text)) (pos 0) (spans '()))
               (loop while (< pos len)
                     do (let ((best nil))
                          (dolist (c codes)
                            (let ((m (kit "SCAN-AT" c text pos)))
                              (when (and m (> (kit "MATCH-END" m) pos) (or (null best) (> (kit "MATCH-END" m) best)))
                                (setf best (kit "MATCH-END" m)))))
                          (let ((end (or best (1+ pos))))
                            (push (list pos end (and best t)) spans)
                            (setf pos end))))
               (nreverse spans))))
      (let* ((small (funcall (symbol-function (find-symbol "CORPUS" lb))))
             (row (symbol-function (find-symbol "ROW" lb)))
             (ref (funcall row :lex-token small (symbol-function (find-symbol "LEX-THOMPSON-TOKEN" lb)) nil)))
        (funcall row :kit-\\G small #'lex-kit-g ref)))))

;;; ---------------------------------------------------------------- the defect, reduced

(defun minimal-cells ()
  (format t "~&~%=== the leftmost-first defect, reduced ===~%")
  (dolist (case '(("(?:ab)*" "ac") ("(?:dc)*" "dcdb") ("(c|a)(?:aab)*" "dca") ("x*" "ab")))
    (destructuring-bind (p s) case
      (format t "~&~16s on ~8s  kit ~s   ppcre ~s   heddle ~s~%" p s
              (first (kit-first (kit "COMPILE-REGEX" p) s))
              (first (our-first (compile-ours :ppcre p) s))
              (first (our-first (compile-ours :thompson p) s))))))

(defun run (clones &key (n 20000) (seed 41) (sections '(:bench :cells :lexer :differential)))
  "The whole comparison, or the SECTIONS named. CLONES is the directory
   holding cl-regex-kit and its five sibling clones."
  (load-neighbour (pathname clones))
  (format t "~&cl-regex-kit ~a~%" (asdf:component-version (asdf:find-system "cl-regex-kit")))
  (when (member :bench sections) (bench))
  (when (member :cells sections) (minimal-cells))
  (when (member :lexer sections) (lexer))
  (when (member :differential sections) (differential n seed)))
