;;;; owned-unicode.lisp — the engine's OWN case mapping and normalisation
;;;; (internal record of 2026-12-08, decisions of 2026-12-08, 2026-12-08, 2026-12-08), part of the OWNED backend of
;;;; cl-xml-vocabularies/unicode since internal record of 2026-12-12 (decision of 2026-12-11): moved from
;;;; src/text/ unchanged but for its package; the host drift oracle stayed
;;;; there (src/text/owned-unicode.lisp).
;;;;
;;;; One Unicode version, +OWNED-UNICODE-VERSION+ (18.0.0, the newest SBCL
;;;; in the window's), answers every upper-case, lower-case, case fold and
;;;; normal form the engine computes outside fn:normalize-unicode: fn:upper-case
;;;; and fn:lower-case (TO-UPPER-CASE, TO-LOWER-CASE), the Unicode
;;;; case-insensitive collation, collation normalisation and tailoring text,
;;;; and the serializer's normalization-form. The tables are the stock pack
;;;; src/unicode/ucd/unicode-18.0.0.tsv (ucd-pack 1, read by READ-UNICODE-PACK;
;;;; decision of 2026-12-08), which tools/ucd-tables.lisp writes from the UCD;
;;;; SB-UNICODE is not asked. (fn:normalize-unicode answers
;;;; from *UNICODE-VERSION*, the seam's processor setting, as before.)
;;;;
;;;; Case mapping is the Unicode Default Case Algorithm with full mappings
;;;; (The Unicode Standard, ch. 3, `Default Case Conversion'): a
;;;; SpecialCasing row without a condition, else UnicodeData's simple
;;;; mapping, else the character itself; SpecialCasing's language-tagged
;;;; rows are never applied (F&O's case functions are locale-insensitive),
;;;; and its one language-independent context, Final_Sigma, is applied in
;;;; LOWER: C is preceded by a Cased character and any Case_Ignorable ones,
;;;; and not followed by any Case_Ignorable ones and a Cased one.
;;;; Normalisation is the seam's UAX #15 (NORMALIZE) over the owned version's
;;;; database.

(in-package #:cl-xml-vocabularies/unicode)

(defparameter +owned-unicode-version+ +stock-unicode-version+
  "THE owned Unicode version (decision of 2026-12-08): the stock version (decision
   2110), tools/ucd-tables.lisp's +OWNED-VERSION+, the stock pack
   src/unicode/ucd/unicode-<version>.tsv.")

(defclass owned-tables ()
  ((database :initarg :database :reader owned-database
             :documentation "The owned version's UNICODE-DATABASE: every question of the
   version seam (general categories, blocks, simple case folds, combining
   classes, decompositions, exclusions and the composites derived from them)
   at the owned version (internal record of 2026-12-08). Normalisation reads it; no other reader
   is switched to it yet (internal record of 2026-12-08 slice 3).")
   (upper :initarg :upper :reader owned-upper :documentation "code -> its full uppercase, a string")
   (lower :initarg :lower :reader owned-lower :documentation "code -> its full lowercase, a string")
   (final-sigma :initarg :final-sigma :reader owned-final-sigma
                :documentation "code -> its lowercase in the Final_Sigma context")
   (folds :initarg :folds :reader owned-folds :documentation "code -> its full case folding (C and F)")
   (cased :initarg :cased :reader owned-cased :type simple-bit-vector)
   (case-ignorable :initarg :case-ignorable :reader owned-case-ignorable :type simple-bit-vector))
  (:documentation "The owned version's case and normalisation tables, read once."))

(defun %mapping-table (pairs rows)
  "A table code -> mapped string: PAIRS (CODE MAPPED …, one code point each)
   first, then ROWS ((CODE . MAPPING) …), which override them."
  (let ((table (make-hash-table)))
    (loop for i from 0 below (length pairs) by 2
          do (setf (gethash (aref pairs i) table) (string (code-char (aref pairs (1+ i))))))
    (loop for (code . mapping) across rows
          do (setf (gethash code table) (map 'string #'code-char mapping)))
    table))

(defun %property-bits (ranges)
  (let ((bits (make-array #x110000 :element-type 'bit :initial-element 0)))
    (loop for i from 0 below (length ranges) by 2
          do (fill bits 1 :start (aref ranges i) :end (1+ (aref ranges (1+ i)))))
    bits))

(defun load-owned-tables (&optional (version +owned-unicode-version+))
  "The OWNED-TABLES of VERSION, read from the stock pack
   src/unicode/ucd/unicode-VERSION.tsv and its manifest (READ-UNICODE-PACK, decision of 2026-12-08)."
  (let ((plist (pack-tables (pack-file version) (pack-file version :manifest t))))
    (unless (equal (getf plist :version) version)
      (error "src/unicode/ucd/unicode-~a.tsv holds Unicode ~a" version (getf plist :version)))
    (make-instance 'owned-tables
                   ;; the whole version seam at the owned version (internal record of 2026-12-08):
                   ;; categories, blocks and simple folds beside normalisation.
                   ;; The seam's own database for the version, one per image
                   ;; (internal record of 2026-12-12), where a second was built here from PLIST:
                   ;; the same pack, so the same tables
                   :database (unicode-database version)
                   :upper (%mapping-table (getf plist :simple-upper) (getf plist :special-upper))
                   :lower (%mapping-table (getf plist :simple-lower) (getf plist :special-lower))
                   :final-sigma (%mapping-table #() (getf plist :final-sigma))
                   :folds (%mapping-table #() (getf plist :case-folds-full))
                   :cased (%property-bits (getf plist :cased))
                   :case-ignorable (%property-bits (getf plist :case-ignorable)))))

(defvar *owned-tables* nil "The owned version's OWNED-TABLES, once read.")

(defun owned-tables ()
  (or *owned-tables* (setf *owned-tables* (load-owned-tables))))

(defun owned-unicode-database ()
  "The owned version's UNICODE-DATABASE: what collation asks a general
   category of (internal record of 2026-12-10), the version its case mapping and normalisation
   answer from, whatever *UNICODE-VERSION* a run binds."
  (owned-database (owned-tables)))

(defun %final-sigma-p (string i tables)
  "Is the character at I of STRING in the Final_Sigma context (SpecialCasing)?"
  (let ((cased (owned-cased tables)) (ignorable (owned-case-ignorable tables)))
    (flet ((cased-follows-p (from step)
             (loop for j = (+ from step) then (+ j step)
                   while (< -1 j (length string))
                   do (let ((c (char-code (char string j))))
                        (cond ((= 1 (sbit cased c)) (return t))
                              ((= 0 (sbit ignorable c)) (return nil)))))))
      (and (cased-follows-p i -1) (not (cased-follows-p i 1))))))

(defun %map-string (string table &optional final-sigma tables)
  "STRING with each character replaced by its entry in TABLE (itself when it
   has none); FINAL-SIGMA's entry instead where the context holds."
  (with-output-to-string (out)
    (loop for ch across string for i from 0
          for code = (char-code ch)
          for mapped = (or (and final-sigma (gethash code final-sigma) (%final-sigma-p string i tables)
                                (gethash code final-sigma))
                           (gethash code table))
          do (if mapped (write-string mapped out) (write-char ch out)))))

(defun %ascii-p (string) (every (lambda (ch) (< (char-code ch) 128)) string))

;;; ── The digest a pack is verified by (internal record of 2026-12-08) ──────────────────────────
;;;
;;; VERIFY-UNICODE-PACK checks an installed pack's SHA-256 against its
;;; manifest; the library has no digest library, so it carries its own. The
;;; host drift oracle that also uses it (OWNED-DRIFT and its cached verdict)
;;; stayed in the engine, src/text/owned-unicode.lisp (internal record of 2026-12-12): it asks the
;;; engine's host layer, which this library does not depend on.

(defun %sha256-hex (octets)
  "The SHA-256 of OCTETS (a vector of (UNSIGNED-BYTE 8)) in lowercase hex
   (FIPS 180-4, 6.2). Here because the text system has no digest library."
  (let* ((k (load-time-value
             (coerce '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
                       #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
                       #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
                       #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
                       #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
                       #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
                       #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
                       #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2)
                     'simple-vector)
             t))
         (h (list #x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19))
         (n (length octets))
         (padded (make-array (* 64 (ceiling (+ n 9) 64)) :element-type '(unsigned-byte 8) :initial-element 0))
         (w (make-array 64)))
    (replace padded octets)
    (setf (aref padded n) #x80)
    (dotimes (i 8) (setf (aref padded (- (length padded) 1 i)) (ldb (byte 8 (* 8 i)) (* 8 n))))
    (flet ((rotr (x c) (logior (ash x (- c)) (ldb (byte 32 0) (ash x (- 32 c)))))
           (add (&rest xs) (ldb (byte 32 0) (reduce #'+ xs))))
      (loop for base from 0 below (length padded) by 64
            do (dotimes (i 16)
                 (setf (svref w i) (loop for j below 4 sum (ash (aref padded (+ base (* 4 i) j)) (* 8 (- 3 j))))))
               (loop for i from 16 below 64
                     for x = (svref w (- i 15)) for y = (svref w (- i 2))
                     do (setf (svref w i) (add (svref w (- i 16)) (logxor (rotr x 7) (rotr x 18) (ash x -3))
                                               (svref w (- i 7)) (logxor (rotr y 17) (rotr y 19) (ash y -10)))))
               (destructuring-bind (a b c d e f g hh) h
                 (dotimes (i 64)
                   (let ((t1 (add hh (logxor (rotr e 6) (rotr e 11) (rotr e 25))
                                  (logxor (logand e f) (logand (lognot e) g)) (svref k i) (svref w i)))
                         (t2 (add (logxor (rotr a 2) (rotr a 13) (rotr a 22))
                                  (logxor (logand a b) (logand a c) (logand b c)))))
                     (psetf hh g g f f e e (add d t1) d c c b b a a (add t1 t2))))
                 (setf h (mapcar #'add h (list a b c d e f g hh))))))
    (format nil "~(~{~8,'0x~}~)" h)))

(defun owned-upper-case (string)
  "STRING's full uppercase in the owned version."
  (cond ((%ascii-p string) (string-upcase string))
        (t (%map-string string (owned-upper (owned-tables))))))

(defun owned-lower-case (string)
  "STRING's full lowercase in the owned version, Final_Sigma applied."
  (cond ((%ascii-p string) (string-downcase string))
        (t (let ((tables (owned-tables)))
             (%map-string string (owned-lower tables) (owned-final-sigma tables) tables)))))

(defun owned-casefold (string)
  "STRING's full case folding (CaseFolding.txt, C and F) in the owned version."
  (cond ((%ascii-p string) (string-downcase string))
        (t (%map-string string (owned-folds (owned-tables))))))

(defun owned-normalize (string form)
  "STRING in normalization FORM (:nfc, :nfd, :nfkc, :nfkd) in the owned version."
  (normalize string form (owned-database (owned-tables))))
