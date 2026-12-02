;;;; text-fragments.lisp — fragment identifiers for TEXT media types.
;;;;
;;;; A fragment identifier's meaning belongs to the media type of the
;;;; resource it is applied to, not to the mechanism applying it. XInclude
;;;; 1.1's fragid is the first consumer (src/xinclude): "for text processing,
;;;; it is interpreted as a [IETF RFC 5147] fragment identifier. For other
;;;; values of parse, implementations should process fragid … in accordance
;;;; with the media type" — so the interpreters live here, one per media
;;;; type, and the default is RFC 5147's for text/plain. Another media type
;;;; registers its own (tools/rev-uri.lisp: text/x-lisp, the revision-URI
;;;; pointer schemes) without the engine depending on the tool.
;;;;
;;;; Two conditions, kept apart for the reason XInclude keeps a fatal error
;;;; apart from a resource error: a fragment that cannot be READ is the
;;;; author's mistake (TEXT-FRAGMENT-SYNTAX-ERROR); one that reads but
;;;; identifies nothing, or fails its integrity check, is a property of the
;;;; resource (TEXT-FRAGMENT-UNRESOLVED), and a consumer may recover.

(in-package #:cl-xml-vocabularies/fn)

(define-condition text-fragment-error (error)
  ((media-type :initarg :media-type :reader text-fragment-media-type)
   (fragment :initarg :fragment :reader text-fragment-fragment)
   (message :initarg :message :reader text-fragment-message))
  (:report (lambda (c s) (format s "fragment ~s of ~a: ~a" (text-fragment-fragment c)
                                 (text-fragment-media-type c) (text-fragment-message c)))))

(define-condition text-fragment-syntax-error (text-fragment-error) ()
  (:documentation "The fragment is not one the media type's syntax admits, or the
   media type has no fragment interpreter here."))

(define-condition text-fragment-unresolved (text-fragment-error) ()
  (:documentation "The fragment is well formed and identifies nothing in this text,
   or its integrity check fails."))

(defvar *text-fragment-interpreters* (make-hash-table :test 'equalp)
  "Media type (lowercase, no parameters) -> function (TEXT FRAGMENT) -> the
   text FRAGMENT identifies, signalling a TEXT-FRAGMENT-ERROR otherwise.")

(defun register-text-fragment-interpreter (media-type fn)
  "Interpret fragments of MEDIA-TYPE text with FN, (TEXT FRAGMENT) -> text."
  (setf (gethash (string-downcase media-type) *text-fragment-interpreters*) fn))

(defun %fragment-fail (kind media-type fragment fmt &rest args)
  (error kind :media-type media-type :fragment fragment :message (apply #'format nil fmt args)))

(defun text-fragment (text fragment media-type)
  "The part of TEXT (a string of MEDIA-TYPE) that FRAGMENT identifies,
   through MEDIA-TYPE's registered interpreter. MEDIA-TYPE \"text\" is
   text/plain, as XInclude 1.1 says of parse=\"text\"."
  (let* ((type (string-downcase (string-trim " " (subseq media-type 0 (or (position #\; media-type)
                                                                         (length media-type))))))
         (type (if (string= type "text") "text/plain" type))
         (fn (gethash type *text-fragment-interpreters*)))
    (unless fn
      (%fragment-fail 'text-fragment-syntax-error type fragment
                      "no fragment identifier is defined here for ~a" type))
    (funcall fn text fragment)))

;;; ── RFC 5147: URI fragment identifiers for the text/plain media type ──
;;;
;;;   text-fragment   = text-scheme 0*( ";" integrity-check )
;;;   text-scheme     = ( char-scheme / line-scheme )
;;;   char-scheme     = "char=" ( position / range )
;;;   line-scheme     = "line=" ( position / range )
;;;   range           = ( position "," [ position ] ) / ( "," position )
;;;   position        = number
;;;   integrity-check = ( length-scheme / md5-scheme ) [ "," mime-charset ]
;;;
;;; Positions are 0-based and fall BETWEEN characters (or lines): char=3,8
;;; is the five characters after the third, line=2,6 the four lines after
;;; the second — XInclude 1.1's own example includes a script's `use'
;;; lines with line=2,6. A position alone identifies a point, so includes
;;; the empty string; a position past the end is the end. A line is a
;;; line's characters and its terminator (CRLF, LF or CR). An integrity
;;; check that fails is UNRESOLVED: RFC 5147 says a client SHOULD NOT then
;;; use the fragment.

(defun %rfc5147-number (s fragment)
  (if (and (plusp (length s)) (every #'digit-char-p s))
      (parse-integer s)
      (%fragment-fail 'text-fragment-syntax-error "text/plain" fragment
                      "~s is not a position" s)))

(defun %rfc5147-range (spec fragment)
  "(values START END) of a position or range; END NIL means the end."
  (let ((comma (position #\, spec)))
    (cond ((null comma) (let ((p (%rfc5147-number spec fragment))) (values p p)))
          ((and (zerop comma) (= (length spec) 1))
           (%fragment-fail 'text-fragment-syntax-error "text/plain" fragment "an empty range"))
          (t (values (if (zerop comma) 0 (%rfc5147-number (subseq spec 0 comma) fragment))
                     (if (= comma (1- (length spec))) nil (%rfc5147-number (subseq spec (1+ comma)) fragment)))))))

(defun %line-starts (text)
  "The character offset at which each line of TEXT begins, and its length."
  (let ((starts (list 0)) (n (length text)))
    (loop with i = 0
          while (< i n)
          do (let ((c (char text i)))
               (cond ((and (char= c #\Return) (< (1+ i) n) (char= (char text (1+ i)) #\Newline))
                      (incf i 2) (push i starts))
                     ((or (char= c #\Newline) (char= c #\Return))
                      (incf i) (push i starts))
                     (t (incf i)))))
    (unless (= (first starts) n) (push n starts))
    (coerce (nreverse starts) 'vector)))

(defun %rfc5147-check (text check fragment)
  "Signal UNRESOLVED when the integrity CHECK (length=N or md5=HEX, an
   optional charset after a comma ignored) does not hold for TEXT."
  (let* ((check (subseq check 0 (or (position #\, check) (length check))))
         (eq (position #\= check))
         (key (and eq (subseq check 0 eq)))
         (value (and eq (subseq check (1+ eq)))))
    (cond ((equal key "length")
           (unless (= (%rfc5147-number value fragment) (length text))
             (%fragment-fail 'text-fragment-unresolved "text/plain" fragment
                             "the text is ~d characters, not ~a" (length text) value)))
          ((equal key "md5")
           (let ((got (format nil "~(~{~2,'0x~}~)"
                              ;; sb-md5 is a contrib the engine does not
                              ;; otherwise load: required when a check asks
                              (coerce (progn (require :sb-md5)
                                             (uiop:symbol-call :sb-md5 :md5sum-sequence
                                                               (sb-ext:string-to-octets text :external-format :utf-8)))
                                      'list))))
             (unless (string-equal got value)
               (%fragment-fail 'text-fragment-unresolved "text/plain" fragment
                               "the text's MD5 is ~a, not ~a" got value))))
          (t (%fragment-fail 'text-fragment-syntax-error "text/plain" fragment
                             "~s is not an integrity check" check)))))

(defun rfc5147-fragment (text fragment)
  "The part of TEXT (text/plain) that the RFC 5147 FRAGMENT identifies."
  (let* ((parts (uiop:split-string fragment :separator ";"))
         (scheme (first parts))
         (eq (position #\= scheme))
         (kind (and eq (subseq scheme 0 eq))))
    (unless (member kind '("char" "line") :test #'equal)
      (%fragment-fail 'text-fragment-syntax-error "text/plain" fragment
                      "the scheme is char= or line="))
    (dolist (check (rest parts)) (%rfc5147-check text check fragment))
    (multiple-value-bind (a b) (%rfc5147-range (subseq scheme (1+ eq)) fragment)
      (if (string= kind "char")
          (let* ((n (length text)) (a (min a n)) (b (min (or b n) n)))
            (if (< a b) (subseq text a b) ""))
          (let* ((starts (%line-starts text)) (lines (1- (length starts)))
                 (a (min a lines)) (b (min (or b lines) lines)))
            (if (< a b) (subseq text (aref starts a) (aref starts b)) ""))))))

(register-text-fragment-interpreter "text/plain" #'rfc5147-fragment)
