;;;; lexer-bench.lisp — stage B baseline for the lexer of
;;;; docs/pike-vm-scope.md (D7/D8, predictions P5/P6), measured BEFORE any
;;;; capture row or longest-prefix entry exists, so stage D judges against
;;;; numbers taken from the engine as it was.
;;;;
;;;; Usage (cold):
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --eval '(asdf:load-system :cl-xml-vocabularies/impl)' \
;;;;        --load tools/lexer-bench.lisp --eval '(lexer-bench:run)'
;;;;
;;;; THE LEXER. Twelve XPath terminal patterns, maximal munch for the END,
;;;; declaration order breaking a tie (the brief's D7 contract), over every
;;;; select/test/match/use/group-by/value attribute of the *.xsl files
;;;; in $CL_XML_VOCABULARIES_WORKLOAD (outside the tree; SKIPPED when the
;;;; variable is unset) — the corpus the open items measured (item 11:
;;;; 518 expressions, at most 28 DFA states). Positions are CHARACTERS; the
;;;; corpus is ASCII, so bytes and characters coincide here, and the byte
;;;; end the real entry will also report (David, item 9) is not yet a column.
;;;;
;;;; THE COLUMNS, each a way the engine can lex:
;;;;   :thompson-stepper  one fused tagged machine, fed a character at a time
;;;;                      until :dead, remembering the last :matched — the
;;;;                      capability that existed before the DFA walk (C3).
;;;;   :lex-token         RE:LEX-TOKEN on the string: one DFA walk per token
;;;;                      (regex-engine C3), no captures.
;;;;   :lex-token-range   RE:LEX-TOKEN-RANGE on the UTF-8 octets — the byte door.
;;;;   :lex-token-groups  RE:LEX-TOKEN with :CAPTURES T over *GROUPED-TOKENS*,
;;;;                      the same lexical grammar with groups on the numbers,
;;;;                      the variable and the braced URI: the capture pass's
;;;;                      cost per grouped token, judged against :lex-token.
;;;; Every column's token sequence must equal the others'; a disagreement is
;;;; printed and the timing for that column is not reported as a result.

(defpackage #:lexer-bench
  (:use #:cl)
  (:local-nicknames (#:re #:heddle))
  (:export #:run #:*tokens*))
(in-package #:lexer-bench)

(defparameter *tokens*
  '((:double     . "(?:\\.[0-9]+|[0-9]+(?:\\.[0-9]*)?)[eE][+\\-]?[0-9]+")
    (:decimal    . "\\.[0-9]+|[0-9]+\\.[0-9]*")
    (:integer    . "[0-9]+")
    (:string-dq  . "\"(?:[^\"]|\"\")*\"")
    (:string-sq  . "'(?:[^']|'')*'")
    (:variable   . "\\$[A-Za-z_][A-Za-z0-9_.\\-]*(?::[A-Za-z_][A-Za-z0-9_.\\-]*)?")
    (:braced-uri . "Q\\{[^{}]*\\}")
    (:qname      . "[A-Za-z_][A-Za-z0-9_.\\-]*(?::[A-Za-z_][A-Za-z0-9_.\\-]*)?")
    (:ws         . "[ \\t\\r\\n]+")
    (:comment    . "\\(:(?:[^:]|:[^)])*:\\)")
    (:op2        . "!=|<=|>=|<<|>>|:=|\\|\\||=>|//|\\.\\.|::")
    (:op1        . "[\\-+*/=<>|,;()\\[\\]{}@?!.:#]"))
  "Bare XPath-dialect token patterns; each column anchors them its own way.")

(defparameter *grouped-tokens*
  '((:double     . "(?:\\.([0-9]+)|([0-9]+)(?:\\.([0-9]*))?)[eE]([+\\-]?[0-9]+)")
    (:decimal    . "\\.([0-9]+)|([0-9]+)\\.([0-9]*)")
    (:integer    . "([0-9]+)")
    (:string-dq  . "\"(?:[^\"]|\"\")*\"")
    (:string-sq  . "'(?:[^']|'')*'")
    (:variable   . "\\$([A-Za-z_][A-Za-z0-9_.\\-]*)(?::([A-Za-z_][A-Za-z0-9_.\\-]*))?")
    (:braced-uri . "Q\\{([^{}]*)\\}")
    (:qname      . "[A-Za-z_][A-Za-z0-9_.\\-]*(?::[A-Za-z_][A-Za-z0-9_.\\-]*)?")
    (:ws         . "[ \\t\\r\\n]+")
    (:comment    . "\\(:(?:[^:]|:[^)])*:\\)")
    (:op2        . "!=|<=|>=|<<|>>|:=|\\|\\||=>|//|\\.\\.|::")
    (:op1        . "[\\-+*/=<>|,;()\\[\\]{}@?!.:#]"))
  "*TOKENS* with capturing groups added where a consumer would read parts —
   the same lexical grammar, so the spans must agree with every column.")

(defun tagged-machine (table)
  (re:compile-tagged-alternation
   (mapcar (lambda (p) (cons (car p) (format nil "^(?:~a)" (cdr p)))) table)))

(defvar *root* (asdf:system-source-directory :cl-xml-vocabularies))(defun sym (name pkg) (or (find-symbol name pkg) (error "no ~a in ~a" name pkg)))
(defun call (name pkg &rest args) (apply (symbol-function (sym name pkg)) args))

;;; ------------------------------------------------------------ corpus

(defun load-doc (path)
  (call "PARSE-XML" "CL-XML-VOCABULARIES/DOM"
        (coerce (with-open-file (in path :external-format :utf-8)
                  (let ((s (make-string (file-length in))))
                    (subseq s 0 (read-sequence s in))))
                '(simple-array character (*)))))

(defparameter +expression-attributes+
  "//Q{http://www.w3.org/1999/XSL/Transform}*/@*[local-name() = ('select','test','match','use','group-by','group-adjacent','value')] ! string(.)")

(defun workload-directory ()
  "The stylesheet corpus directory, from CL_XML_VOCABULARIES_WORKLOAD, or
   NIL when it is unset. No default: the corpus is not in the tree
   (2026-10-17)."
  (let ((dir (uiop:getenv "CL_XML_VOCABULARIES_WORKLOAD")))
    (and dir (plusp (length dir))
         (uiop:ensure-directory-pathname dir))))

(defun corpus ()
  "The expressions joined by newlines — one subject, as a lexer sees a file."
  (let ((out (make-string-output-stream)))
    (dolist (f (sort (directory (merge-pathnames "*.xsl" (workload-directory)))
                     #'string< :key #'namestring))
      (let* ((env (call "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL" :context-item (load-doc f)))
             (r (call "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL" +expression-attributes+
                      :environment env)))
        (dolist (s (if (listp r) r (list r)))
          (write-string s out) (write-char #\Newline out))))
    (coerce (get-output-stream-string out) 'simple-string)))

(defun scaled (text target-length)
  (let ((out (make-string-output-stream)))
    (loop while (< (file-position out) target-length)
          do (write-string text out))
    (coerce (get-output-stream-string out) 'simple-string)))

;;; ------------------------------------------------------------ lexers
;;; Each returns a list of (start end lexed-p): a character no pattern
;;; matches becomes a one-character span with LEXED-P NIL, so every column
;;; covers the subject and the sequences are comparable. The flag is not
;;; decoration. The first version returned bare (start . end), and a column
;;; that could not lex a one-character operator produced exactly the span a
;;; column that DID lex it produced — so the pcre2 columns "agreed" while
;;; matching no operator at all (the \] translation defect, 2026-09-14).

(defun lex-thompson-stepper (text)
  (let* ((machine (let ((re:*regex-backend* :thompson))
                    (re:compile-tagged-alternation
                     (mapcar (lambda (p) (cons (car p) (format nil "^(?:~a)" (cdr p))))
                             *tokens*))))
         (stepper (re:make-regex-stepper machine))
         (len (length text)) (pos 0) (spans '()))
    (loop while (< pos len)
          do (re:stepper-reset stepper)
             (let ((last nil))
               (loop for i from pos below len
                     for v = (re:stepper-feed stepper (schar text i))
                     do (when (eq v :matched) (setf last (1+ i)))
                        (when (eq v :dead) (return)))
               (let ((end (or last (1+ pos))))
                 (push (list pos end (and last t)) spans)
                 (setf pos end))))
    (nreverse spans)))

(defun lex-with-token (text &key (table *tokens*) captures)
  (let ((machine (tagged-machine table))
        (len (length text)) (pos 0) (spans '()))
    (loop while (< pos len)
          do (multiple-value-bind (tag end) (re:lex-token machine text :start pos :captures captures)
               (let* ((lexed (and tag (> end pos)))
                      (end (if lexed end (1+ pos))))
                 (push (list pos end lexed) spans)
                 (setf pos end))))
    (nreverse spans)))

(defun lex-thompson-token (text) (lex-with-token text))

(defun lex-thompson-token-groups (text) (lex-with-token text :table *grouped-tokens* :captures t))

(defun lex-thompson-token-range (text)
  (let ((machine (tagged-machine *tokens*))
        (bytes (sb-ext:string-to-octets text :external-format :utf-8))
        (pos 0) (spans '()))
    ;; ASCII corpus: byte offsets are character offsets (asserted in RUN).
    (loop while (< pos (length bytes))
          do (multiple-value-bind (tag end) (re:lex-token-range machine bytes pos (length bytes) :captures nil)
               (let* ((lexed (and tag (> end pos)))
                      (end (if lexed end (1+ pos))))
                 (push (list pos end lexed) spans)
                 (setf pos end))))
    (nreverse spans)))

;;; The :pcre2-wrapper, :pcre2-bytes and :pcre2-jit-raw columns were REMOVED
;;; 2026-09-24 with the :pcre2 adapter and the cl-pcre2 dependency (narrative
;;; heddle-delegation-no-pcre2-2026-09). Their numbers stand in
;;; docs/regex-engine-scope.md (C3, C8) as measured.

;;; ------------------------------------------------------------ timing

(defun best-of (n thunk)
  (let ((best most-positive-fixnum) (result nil))
    (dotimes (i n)
      (let ((t0 (get-internal-real-time)))
        (setf result (funcall thunk))
        (setf best (min best (- (get-internal-real-time) t0)))))
    (values (/ (* best 1d9) internal-time-units-per-second) result)))

(defun row (label text lexer reference)
  (multiple-value-bind (ns spans) (best-of 5 (lambda () (funcall lexer text)))
    (let ((agree (or (null reference) (equal spans reference))))
      (format t "~&  ~20a ~9d chars  ~7d tokens (~d unlexed)  ~10,1f ns/token  ~:[DISAGREES — not a result~;agrees~]~%"
              label (length text) (length spans) (count nil spans :key #'third)
              (/ ns (max 1 (length spans))) agree)
      spans)))

(defun run ()
  (unless (workload-directory)
    (format t "~&=== lexer baseline: SKIPPED (CL_XML_VOCABULARIES_WORKLOAD is not set) ===~%")
    (return-from run nil))
  (let* ((small (corpus))
         (large (scaled small 1000000)))
    (assert (every (lambda (c) (< (char-code c) 128)) small) ()
            "corpus is not ASCII — the :lex-token-range column's offsets would be bytes")
    (format t "~&=== lexer baseline (docs/pike-vm-scope.md stage B, item 12) ===~%")
    (format t "  ~d token patterns, maximal munch, declaration-order ties~%" (length *tokens*))
    (let ((ref (row :thompson-stepper small #'lex-thompson-stepper nil)))
      (row :lex-token small #'lex-thompson-token ref)
      (row :lex-token-range small #'lex-thompson-token-range ref)
      (row :lex-token-groups small #'lex-thompson-token-groups ref)
      )
    (let ((ref (row :thompson-stepper large #'lex-thompson-stepper nil)))
      (row :lex-token large #'lex-thompson-token ref)
      (row :lex-token-range large #'lex-thompson-token-range ref)
      (row :lex-token-groups large #'lex-thompson-token-groups ref)
      )
    ))
