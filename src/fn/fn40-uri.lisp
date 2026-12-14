;;;; fn40-uri.lisp — the F&O 4.0 URI functions: fn:decode-from-uri,
;;;; fn:parse-uri, fn:build-uri.
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026 (its {xml-fix} header has the retrieval).
;;;; Section numbers below are that draft's: 7.1 fn:decode-from-uri, 7.6.1
;;;; Record fn:uri-structure-record, 7.6.2 fn:parse-uri, 7.6.3 fn:build-uri.
;;;;
;;;; HOW THEY LIVE HERE. Like every 4.0 function (fn40.lisp's header): the
;;;; names are in the standard function namespace, and ENV-RESOLVE-FUNCTION
;;;; withholds them from a 3.1 host by a set derived from the two signature
;;;; tables. Nothing in this file asks the version.
;;;;
;;;; WHY NOT %URI-COMPONENTS. That function (uri-schemes.lisp) is RFC 3986
;;;; appendix B, which is what fn:resolve-uri needs: every string splits,
;;;; and a scheme is any run before the first colon. fn:parse-uri is
;;;; deliberately NOT that. The draft says so — `this function also attempts
;;;; to account for strings that are not valid URIs but that often appear in
;;;; URI-adjacent spaces, such as file names' — and gives its own ordered
;;;; transformations: backslashes become slashes first, a scheme needs two
;;;; characters (so `c:/dir' is a drive, not the scheme `c'), a file path is
;;;; recognised with or without a scheme, and the authority is split by four
;;;; regular expressions of its own. The two agree on one step only, the
;;;; fragment and the query (first `#', then first `?'); that step is
;;;; %URI-SPLIT-FRAGMENT-AND-QUERY here. Running the appendix-B expression
;;;; for it would also split a scheme and an authority this function must
;;;; not take.
;;;;
;;;; Each step of 7.6.2 is one function below, in the draft's order, so the
;;;; text can be laid beside the code.

(in-package #:cl-xml-vocabularies/fn)

;;; ------------------------------------------------------------------
;;; 7.1 fn:decode-from-uri
;;; ------------------------------------------------------------------

(defconstant +replacement-character+ (code-char #xFFFD))

(defun %xml-character-code-p (code)
  "Is CODE a character XML 1.0 admits (production [2] Char), or one the
   4.0 rule adds (PERMITTED-UNDER-40-P, internal record of 2026-11-14) — fn:decode-from-uri is
   a 4.0 function, so the C0 controls XML 1.1 admits decode as themselves
   (QT4 decode-from-uri-19: `%01' is U+0001)."
  (or (= code #x9) (= code #xA) (= code #xD)
      (<= #x20 code #xD7FF) (<= #xE000 code #xFFFD) (<= #x10000 code #x10FFFF)
      (permitted-under-40-p code)))

(defun %uri-escaped-octets (value)
  "VALUE as the octets spec:fn-40#func-decode-from-uri “fn:decode-from-uri” reads it as: `the value is first
   converted to a sequence of octets. Any substring that matches the
   regular expression %[a-fA-F0-9][a-fA-F0-9] is replaced with an octet
   for the two-digit hexadecimal number that follows the percent sign.
   Characters that are not part of such a substring are replaced with the
   octets of their UTF-8 encoding.' A percent sign that begins no such
   substring: `If % is followed by up to two characters that are not
   hexadecimal digits, these characters are replaced by octets xEF, xBF,
   and xBD' — the sign and up to two OCTETS after it become one
   replacement character (`%', `%X', `%AX' and `%XA' each; `%1X!' leaves
   the `!').

   Octets, not characters, is how QT4 reads `up to two characters':
   decode-from-uri-14 and -15 expect `%ü!' to leave the `!' and `%üü' to
   leave one `ü' — the two octets of the first `ü' are what is consumed.
   The draft's own examples are all ASCII and do not tell the two apart."
  (let* ((source (text:encode-string value))
         (octets (make-array (length source) :element-type '(unsigned-byte 8)
                                             :adjustable t :fill-pointer 0))
         (i 0) (n (length source)))
    (flet ((hex-at (k) (and (< k n) (digit-char-p (code-char (aref source k)) 16))))
      (loop while (< i n)
            do (let ((octet (aref source i)))
                 (cond ((/= octet #x25) (vector-push-extend octet octets) (incf i))
                       ((and (hex-at (+ i 1)) (hex-at (+ i 2)))
                        (vector-push-extend (+ (* 16 (hex-at (+ i 1))) (hex-at (+ i 2))) octets)
                        (incf i 3))
                       (t (dolist (b '(#xEF #xBF #xBD)) (vector-push-extend b octets))
                          (setf i (min n (+ i 3))))))))
    octets))

(defun %utf8-sequence-length (lead)
  "How many octets the UTF-8 sequence that LEAD begins has, or NIL when
   LEAD begins none (a continuation octet, or an octet UTF-8 never uses)."
  (cond ((< lead #x80) 1)
        ((<= #xC2 lead #xDF) 2)
        ((<= #xE0 lead #xEF) 3)
        ((<= #xF0 lead #xF4) 4)))

(defun %decode-utf8-leniently (octets)
  "OCTETS read as UTF-8 the way spec:fn-40#func-decode-from-uri “fn:decode-from-uri” reads them: `If an invalid
   UTF-8 octet sequence is encountered, the octets that have successfully
   been parsed are replaced with a Unicode replacement character', and the
   octet that broke the sequence is read again as the start of the next
   (xF0 x9F x92 x41 is one replacement character and `A'; xF0 xF0 x9F x92
   xA1 is one and U+1F4A1). `Similarly, a UTF-8 octet sequence that
   represents a codepoint that is not a valid XML character is replaced
   with a Unicode replacement character' (x00)."
  (with-output-to-string (out)
    (let ((i 0) (n (length octets)))
      (loop while (< i n)
            do (let* ((lead (aref octets i))
                      (need (%utf8-sequence-length lead)))
                 (if (null need)
                     (progn (write-char +replacement-character+ out) (incf i))
                     (let ((code (case need
                                   (1 lead)
                                   (2 (logand lead #x1F))
                                   (3 (logand lead #x0F))
                                   (t (logand lead #x07))))
                           (taken 1))
                       ;; the continuation octets, as far as they continue
                       (loop while (and (< taken need) (< (+ i taken) n)
                                        (= (logand (aref octets (+ i taken)) #xC0) #x80))
                             do (setf code (logior (ash code 6)
                                                   (logand (aref octets (+ i taken)) #x3F)))
                                (incf taken))
                       (write-char (if (and (= taken need)
                                            ;; not an overlong form, and a character XML has
                                            (>= code (case need (1 0) (2 #x80) (3 #x800) (t #x10000)))
                                            (%xml-character-code-p code))
                                       (code-char code)
                                       +replacement-character+)
                                   out)
                       (incf i taken))))))))

(defun %uri-decode (value)
  "VALUE with its URI escapes decoded: spec:fn-40#func-decode-from-uri “fn:decode-from-uri”'s two steps, the
   octets (%URI-ESCAPED-OCTETS) and their lenient reading as UTF-8
   (%DECODE-UTF8-LENIENTLY). The one decoder fn:decode-from-uri is and
   fn:parse-uri's `uri decoding' means: `Applying uri decoding is
   equivalent to calling fn:decode-from-uri on the string.' Total: every
   string decodes."
  (if (find #\% value)
      (%decode-utf8-leniently (%uri-escaped-octets value))
      value))

(defun fn:|decode-from-uri| (value)
  "fn:decode-from-uri($value as xs:string?) as xs:string  (spec:fn-40#func-decode-from-uri “fn:decode-from-uri”)

   `If $value is the empty sequence, the function returns the zero-length
   string.' Otherwise %URI-DECODE. A plus sign is a plus sign: `Plus signs
   are no longer decoded as spaces.'"
  (if (null value) "" (%uri-decode (to-xpath-string value))))

;;; ------------------------------------------------------------------
;;; 7.6.2 fn:parse-uri — the options, and what an implementation knows
;;; ------------------------------------------------------------------

(defparameter +uri-hierarchical-schemes+
  '("file" "ftp" "http" "https" "ldap" "ldaps" "sftp" "ssh" "telnet" "ws" "wss")
  "Schemes this implementation knows to be hierarchical. spec:fn-40#func-parse-uri “fn:parse-uri”
   leaves the set to the implementation: `If the scheme is known to be
   hierarchical, or known not to be hierarchical, then hierarchical is set
   accordingly.'")

(defparameter +uri-non-hierarchical-schemes+
  '("jar" "mailto" "news" "tag" "tel" "urn")
  "Schemes this implementation knows NOT to be hierarchical (see
   +URI-HIERARCHICAL-SCHEMES+).")

(defparameter +uri-default-ports+
  '(("http" . 80) ("https" . 443) ("ftp" . 21) ("ssh" . 22))
  "spec:fn-40#func-parse-uri “fn:parse-uri”: `Implementations should recognize the default ports
   for http (80), https (443), ftp (21), and ssh (22). Exactly which ports
   are recognized is implementation-defined.' These four.")

(defun %scheme-equal (scheme name)
  "`Comparison of scheme and authority components is case insensitive.'"
  (and scheme (string-equal scheme name)))

(defun %scheme-known-as (scheme)
  ":HIERARCHICAL, :NON-HIERARCHICAL or NIL (not known) for SCHEME."
  (cond ((null scheme) nil)
        ((member scheme +uri-hierarchical-schemes+ :test #'string-equal) :hierarchical)
        ((member scheme +uri-non-hierarchical-schemes+ :test #'string-equal) :non-hierarchical)))

(defun %uri-option (options name)
  "The boolean option NAME of a URI function's $options map, false when the map is empty,
   absent or silent on it. spec:fn-40#func-parse-uri “7.6.2 fn:parse-uri” and
   spec:fn-40#func-build-uri “7.6.3 fn:build-uri” declare each `Type: xs:boolean', and the
   value is converted to it (spec:fn-40#options “1.7 Options”) by the converter every
   option shares (%OPTION-BOOLEAN over %OPTION-COERCED). Until 2026-12-06 it was read by its
   effective boolean value: the string 'false', xs:untypedAtomic('false') and 1 turned the
   option ON, () off, and an array or a map was FORG0006 (internal record of 2026-12-06, decisions of 2026-12-05 and
   1326)."
  (let ((options (if (and (consp options) (null (cdr options))) (car options) options)))
    (and (xm:xdm-map-p options)
         (%option-boolean options name "fn:parse-uri" nil))))

(defun %default-port-p (scheme port)
  (let ((known (cdr (assoc scheme +uri-default-ports+ :test #'string-equal))))
    (and known port (eql known port))))

(defun %password-in-userinfo-p (userinfo)
  "Does USERINFO hold a non-empty password (`user:secret')?"
  (let ((colon (and userinfo (position #\: userinfo))))
    (and colon (< (1+ colon) (length userinfo)))))

;;; ------------------------------------------------------------------
;;; 7.6.2 fn:parse-uri — the transformations, in the draft's order
;;; ------------------------------------------------------------------

(defun %uri-split-fragment-and-query (string)
  "STRING less its fragment and query: (values REST QUERY FRAGMENT), an
   absent part NIL. The fragment is what follows the first `#', the query
   what follows the first `?' of the rest — the split RFC 3986 appendix B
   makes too (%URI-COMPONENTS), and spec:fn-40#func-parse-uri “fn:parse-uri”'s `If the string
   matches ^(.*?)#(.*)$ …' and `^(.*?)\\?(.*)$'. Neither is decoded here."
  (let* ((hash (position #\# string))
         (fragment (and hash (subseq string (1+ hash))))
         (string (if hash (subseq string 0 hash) string))
         (mark (position #\? string)))
    (values (if mark (subseq string 0 mark) string)
            (and mark (subseq string (1+ mark)))
            fragment)))

(defun %uri-split-scheme (string)
  "(values SCHEME REST): `If the string matches
   ^([a-zA-Z][A-Za-z0-9\\+\\-\\.]+):(.*)$: the scheme is the first match
   group and the string is the second match group. Otherwise, the scheme
   is the empty sequence and the string is unchanged.' Two characters at
   least, so a drive letter is not a scheme."
  (let ((colon (position #\: string)))
    (if (and colon (>= colon 2)
             (alpha-char-p (char string 0)) (< (char-code (char string 0)) 128)
             (loop for k from 1 below colon
                   always (let ((c (char string k)))
                            (and (< (char-code c) 128)
                                 (or (alphanumericp c) (find c "+-."))))))
        (values (subseq string 0 colon) (subseq string (1+ colon)))
        (values nil string))))

(defun %uri-drive-path (string)
  "For `If the string matches ^/*([a-zA-Z][:|].*)$': the string that
   results — `a single solidus followed by the first match group with the
   second character changed to a colon, if necessary' — or NIL when
   STRING is no such path."
  (let ((start (or (position #\/ string :test #'char/=) (length string))))
    (when (and (< (1+ start) (length string))
               (alpha-char-p (char string start)) (< (char-code (char string start)) 128)
               (find (char string (1+ start)) ":|"))
      (concatenate 'string "/" (string (char string start)) ":" (subseq string (+ start 2))))))

(defun %uri-file-parts (string unc-path)
  "The scheme being file: (values STRING FILEPATH) by the three cases of
   spec:fn-40#func-parse-uri “fn:parse-uri” — a UNC path when the option asks for one and the
   string `matches ^/*(//[^/].*)$'; a drive path, `If the string begins
   ^//*[A-Za-z]:/ then all but one leading slash is removed from string
   and the filepath is the string with all leading slashes removed';
   `Otherwise, the filepath and string are the string with any sequence of
   leading slashes replaced by a single slash.'"
  (let* ((slashes (or (position #\/ string :test #'char/=) (length string)))
         (rest (subseq string slashes)))
    (cond ((and unc-path (>= slashes 2) (plusp (length rest)))
           (let ((unc (concatenate 'string "//" rest)))
             (values unc unc)))
          ((and (>= slashes 1) (>= (length rest) 3)
                (alpha-char-p (char rest 0)) (< (char-code (char rest 0)) 128)
                (char= (char rest 1) #\:) (char= (char rest 2) #\/))
           (values (concatenate 'string "/" rest) rest))
          (t (let ((single (if (plusp slashes) (concatenate 'string "/" rest) string)))
               (values single single))))))

(defun %uri-hierarchical-authority (string)
  "The scheme being hierarchical: (values AUTHORITY STRING) — `If the
   string matches ^//([^/]+)$, the authority is the first match group and
   the string is empty. If the string matches ^//([^/]*)(/.*)$, the
   authority is the first match group and the string is the second match
   group. Otherwise, the authority is the empty sequence and the string
   is unchanged.'"
  (if (and (>= (length string) 2) (string= "//" string :end2 2))
      (let ((slash (position #\/ string :start 2)))
        ;; (`[^/]*' matches nothing too: `////host' has an empty authority
        ;; and the string `//host'. An empty authority is no authority: the
        ;; field is the empty sequence, QT4 fn-parse-uri-046f, -048b, -049b.)
        (cond (slash (values (and (> slash 2) (subseq string 2 slash)) (subseq string slash)))
              ((> (length string) 2) (values (subseq string 2) ""))
              (t (values nil string))))
      (values nil string)))

(defun %uri-authority-parts (authority)
  "(values USERINFO HOST PORT) of AUTHORITY, PORT still a string, by the
   regular expressions of spec:fn-40#func-parse-uri “fn:parse-uri”:
     userinfo  ^(([^@]*)@)(.*)(:([^:]*))?$                 group 2
     host      ^(([^@]*)@)?(\\[[^\\]]*\\])(:([^:]*))?$     group 3, else
               ^(([^@]*)@)?\\[.*$                          FOUR0001, else
               ^(([^@]*)@)?([^:]+)(:([^:]*))?$             group 3
     port      group 5 of whichever host expression matched
   `In a properly constructed RFC 3986 URI, the only place where square
   brackets may occur is around the IPv6/IPvFuture IP address.'"
  (let* ((at (position #\@ authority))
         (userinfo (and at (subseq authority 0 at)))
         (rest (if at (subseq authority (1+ at)) authority)))
    (flet ((host-and-port (host after)
             ;; AFTER is `' or `:port', the port holding no colon
             (cond ((string= after "") (values userinfo host nil))
                   ((and (char= (char after 0) #\:) (not (find #\: after :start 1)))
                    (values userinfo host (subseq after 1)))
                   (t :no-match))))
      (cond ((and (plusp (length rest)) (char= (char rest 0) #\[))
             (let* ((close (position #\] rest))
                    (answer (and close
                                 (multiple-value-list
                                  (host-and-port (subseq rest 0 (1+ close)) (subseq rest (1+ close)))))))
               (if (and answer (not (eq (first answer) :no-match)))
                   (values-list answer)
                   (error "err:FOUR0001 — fn:parse-uri: an open square bracket in the authority ~s is not matched by a close square bracket"
                          authority))))
            (t (let* ((colon (position #\: rest))
                      (host (subseq rest 0 (or colon (length rest))))
                      (answer (and (plusp (length host))
                                   (multiple-value-list
                                    (host-and-port host (subseq rest (length host)))))))
                 (if (and answer (not (eq (first answer) :no-match)))
                     (values-list answer)
                     (values userinfo nil nil))))))))

(defun %uri-query-parameters (query)
  "The query-parameters map of QUERY, NIL for none: `Tokenize the query
   on the ampersand. For each token, identify the key and the value. If
   the token contains an equal sign, the key is the string that precedes
   the first equal sign, form decoded, and the value is the remainder of
   the token, after the first equal sign, form decoded. If the token does
   not contain an equal sign, key is the empty string and the value is
   equal to the token, form decoded. … If the key already exists in the
   map, add the value to a list of values associated with that key.'
   Form decoding is a plus sign read as a space, then uri decoding."
  (when query
    (let ((pairs '()))
      (flet ((form-decode (s) (%uri-decode (substitute #\Space #\+ s))))
        (dolist (token (uiop:split-string query :separator "&"))
          (let* ((equals (position #\= token))
                 (key (if equals (form-decode (subseq token 0 equals)) ""))
                 (value (form-decode (if equals (subseq token (1+ equals)) token)))
                 (seen (assoc key pairs :test #'string=)))
            (if seen
                (setf (cdr seen) (append (cdr seen) (list value)))
                (push (cons key (list value)) pairs)))))
      (xm:map-from-pairs
       (mapcar (lambda (pair) (cons (car pair) (if (rest (cdr pair)) (cdr pair) (second pair))))
               (nreverse pairs))))))

(defun %uri-port-number (port)
  "PORT, the authority's port as written, as the xs:integer the record
   holds, or NIL when it is absent, empty or not a number."
  (and port (plusp (length port)) (every #'digit-char-p port)
       (parse-integer port)))

(defun %parse-uri-scheme-and-kind (string unc-path)
  "(values SCHEME STRING HIERARCHICAL EXPLICIT-SCHEME) for STRING, already
   without its fragment and query. The scheme as written
   (%URI-SPLIT-SCHEME; EXPLICIT-SCHEME is that one, which `absolute' is
   judged by before a file path is recognised). Then, `If scheme is the
   empty sequence or file': a drive path makes the scheme file
   (%URI-DRIVE-PATH), and `Otherwise, if unc-path is true: the scheme is
   file and the string is unchanged.' Then HIERARCHICAL — :TRUE, :FALSE
   or NIL for not known: `If the scheme is known to be hierarchical, or
   known not to be hierarchical, then hierarchical is set accordingly. If
   the implementation does not know … if the string is the zero-length
   string, hierarchical is the empty sequence (i.e. not known), otherwise
   hierarchical is true if string begins with U+002F and false
   otherwise.'"
  (multiple-value-bind (explicit-scheme string) (%uri-split-scheme string)
    (let ((scheme explicit-scheme))
      (when (or (null scheme) (%scheme-equal scheme "file"))
        (let ((drive (%uri-drive-path string)))
          (cond (drive (setf scheme "file" string drive))
                (unc-path (setf scheme "file")))))
      (values scheme string
              (case (%scheme-known-as scheme)
                (:hierarchical :true)
                (:non-hierarchical :false)
                (t (cond ((string= string "") nil)
                         ((char= (char string 0) #\/) :true)
                         (t :false))))
              explicit-scheme))))

(defun %parse-uri-remainder (scheme string hierarchical unc-path)
  "(values AUTHORITY STRING FILEPATH) — `Identify the remaining components
   according to the scheme and whether or not the URI is hierarchical':
   for the file scheme no authority and %URI-FILE-PARTS; for a
   hierarchical URI %URI-HIERARCHICAL-AUTHORITY; otherwise `The authority
   is the empty sequence and the string is unchanged.' And `If the scheme
   is the empty sequence, filepath is also the whole string.'"
  (cond ((%scheme-equal scheme "file")
         (multiple-value-bind (string filepath) (%uri-file-parts string unc-path)
           (values nil string filepath)))
        (t (multiple-value-bind (authority string)
               (if (eq hierarchical :true)
                   (%uri-hierarchical-authority string)
                   (values nil string))
             (values authority string
                     (and (null scheme) (plusp (length string)) string))))))

(defun %parse-uri-authority (authority scheme options)
  "(values USERINFO HOST PORT) for the record, PORT an integer:
   %URI-AUTHORITY-PARTS, then the two options that discard — a userinfo
   with a non-empty password `is discarded and set to the empty sequence
   unless the allow-deprecated-features option is true', and under
   omit-default-ports a port `is discarded … if the port number is the
   same as the default port for the given scheme'."
  (if (null authority)
      (values nil nil nil)
      (multiple-value-bind (userinfo host port) (%uri-authority-parts authority)
        (let ((port (%uri-port-number port)))
          (values (and (or (not (%password-in-userinfo-p userinfo))
                           (%uri-option options "allow-deprecated-features"))
                       userinfo)
                  host
                  (and (not (and (%uri-option options "omit-default-ports")
                                 (%default-port-p scheme port)))
                       port))))))

(defun fn:|parse-uri| (value &optional options)
  "fn:parse-uri($value as xs:string?, $options as map(*)? := {})
   as fn:uri-structure-record?  (spec:fn-40#func-parse-uri “fn:parse-uri”)

   `If $value is the empty sequence, the result is the empty sequence.'
   Otherwise the transformations `are applied in the following order',
   each a function above: backslashes to slashes; the fragment and the
   query (%URI-SPLIT-FRAGMENT-AND-QUERY); the scheme, a file path with or
   without one, and whether the URI is hierarchical
   (%PARSE-URI-SCHEME-AND-KIND); the file, hierarchical and
   non-hierarchical remainders (%PARSE-URI-REMAINDER); the authority's
   parts (%PARSE-URI-AUTHORITY); the path, its segments, the query
   parameters and the file path. The record has every field; an absent
   component is the empty sequence."
  ;; an undescribed option is XPTY0004 (%OPTIONS-MAP-40, X45a)
  (%options-map-40 options "parse-uri" "fn:parse-uri")
  (when value
    (let ((uri (to-xpath-string value))
          (unc-path (%uri-option options "unc-path")))
      (multiple-value-bind (string query fragment)
          (%uri-split-fragment-and-query (substitute #\/ #\\ uri))
        ;; the fragment is uri decoded; a zero-length one, or query, is discarded
        (setf fragment (and fragment (plusp (length fragment)) (%uri-decode fragment))
              query (and query (plusp (length query)) query))
        (multiple-value-bind (scheme string hierarchical explicit-scheme)
            (%parse-uri-scheme-and-kind string unc-path)
          (multiple-value-bind (authority string filepath)
              (%parse-uri-remainder scheme string hierarchical unc-path)
            (multiple-value-bind (userinfo host port)
                (%parse-uri-authority authority scheme options)
              (xm:map-from-pairs
               (list (cons "uri" uri)
                     (cons "scheme" scheme)
                     ;; `If the scheme is not empty and the fragment is empty,
                     ;; absolute is true'; `If the URI is not hierarchical,
                     ;; absolute is the empty sequence.'
                     (cons "absolute" (and explicit-scheme (null fragment)
                                           (not (eq hierarchical :false))
                                           (xt:xpath-bool t)))
                     (cons "hierarchical" (and hierarchical (xt:xpath-bool (eq hierarchical :true))))
                     (cons "authority" authority)
                     (cons "userinfo" userinfo)
                     (cons "host" host)
                     (cons "port" port)
                     (cons "path" (and (plusp (length string)) string))
                     (cons "query" query)
                     (cons "fragment" fragment)
                     (cons "path-segments"
                           (and (plusp (length string))
                                (mapcar #'%uri-decode (uiop:split-string string :separator "/"))))
                     (cons "query-parameters" (%uri-query-parameters query))
                     (cons "filepath" (and filepath (%uri-decode filepath))))))))))))

;;; ------------------------------------------------------------------
;;; 7.6.3 fn:build-uri
;;; ------------------------------------------------------------------

(defun %uri-escape-exclusively (string characters)
  "STRING with its control characters (`codepoints less than 0x20') and
   exclusively CHARACTERS replaced `with their percent-escaped forms' —
   the three encodings of spec:fn-40#func-build-uri “fn:build-uri” differ only in CHARACTERS."
  (with-output-to-string (out)
    (loop for c across string
          do (if (or (< (char-code c) #x20) (find c characters))
                 (format out "%~2,'0X" (char-code c))
                 (write-char c out)))))

(defun %uri-field (parts name)
  "The field NAME of the record PARTS when it is PRESENT — `a field is
   considered to be present if it is supplied and its value is
   non-empty' — else NIL. A one-item value is the item; a longer sequence
   stands as the list it is."
  (let ((v (xm:map-lookup parts name)))
    (cond ((null v) nil)
          ((and (consp v) (null (cdr v))) (car v))
          (t v))))

(defun %uri-field-string (parts name)
  "%URI-FIELD as a string, NIL when absent or zero-length."
  (let ((v (%uri-field parts name)))
    (and v (let ((s (to-xpath-string v))) (and (plusp (length s)) s)))))

(defun %build-uri-authority (parts scheme options)
  "The authority fn:build-uri adds, or NIL: from userinfo, host and port
   when any of them is present — a password dropped unless
   allow-deprecated-features, a default port dropped under
   omit-default-ports — as
     concat(if (exists($userinfo)) { $userinfo || \"@\" }, $host,
            if (exists($port)) { \":\" || $port })
   and otherwise the authority field as it stands: `no attempt is made to
   determine if a password or standard port are present'."
  (let* ((userinfo (%uri-field-string parts "userinfo"))
         (host (%uri-field-string parts "host"))
         (port-field (%uri-field parts "port"))
         (port (and port-field (to-xpath-string port-field))))
    (when (and (%password-in-userinfo-p userinfo)
               (not (%uri-option options "allow-deprecated-features")))
      (setf userinfo nil))
    (when (and port (%uri-option options "omit-default-ports")
               (%default-port-p scheme (%uri-port-number port)))
      (setf port nil))
    (if (or userinfo host port)
        (format nil "~@[~a@~]~@[~a~]~@[:~a~]" userinfo host port)
        (%uri-field-string parts "authority"))))

(defun %build-uri-path (parts non-hierarchical)
  "The path: from path-segments when that field is present — joined by
   solidus, each segment escaped unless the URI is non-hierarchical
   (`That is “[#0-#20%/\\?\\#\\[\\]]”') — `Otherwise the value of the path
   field is used. If neither are present, a zero-length string is used
   for the path.'"
  (let ((segments (xm:map-lookup parts "path-segments")))
    (if segments
        (format nil "~{~a~^/~}"
                (mapcar (lambda (segment)
                          (let ((s (to-xpath-string segment)))
                            (if non-hierarchical s (%uri-escape-exclusively s " %/?#[]"))))
                        (if (listp segments) segments (list segments))))
        (or (%uri-field-string parts "path") ""))))

(defun %build-uri-query (parts)
  "The query, or NIL: from query-parameters when present — `For each key
   and each value associated with that key in turn: If the key is a
   zero-length string, the string constructed is the encoded value.
   Otherwise, the string constructed is the value of the key, encoded,
   followed by an equal sign, followed by the value, encoded', joined by
   ampersands (`That is “[#0-#20%=&\\#\\+\\[\\]]”') — and otherwise the
   query field."
  (let ((parameters (%uri-field parts "query-parameters")))
    (if (and (xm:xdm-map-p parameters) (plusp (xm:map-size parameters)))
        (let ((strings '()))
          (flet ((encode (v) (%uri-escape-exclusively (to-xpath-string v) " %=&#+[]")))
            (xm:do-map (key values parameters)
              (dolist (value (if (listp values) values (list values)))
                (push (if (string= (to-xpath-string key) "")
                          (encode value)
                          (format nil "~a=~a" (encode key) (encode value)))
                      strings))))
          (format nil "~{~a~^&~}" (nreverse strings)))
        (%uri-field-string parts "query"))))

(defun fn:|build-uri| (parts &optional options)
  "fn:build-uri($parts as fn:uri-structure-record, $options as map(*)? :=
   {}) as xs:string  (spec:fn-40#func-build-uri “fn:build-uri”)

   `A URI is composed from a scheme, authority, path, query, and
   fragment.' The scheme and its delimiter — a colon for a
   non-hierarchical URI, `://' otherwise (the draft of 11 November 2026:
   `The unc-path option was dropped', and with it the `:////' delimiter
   the draft of 28 October gave file under unc-path, internal record of 2026-11-16);
   the authority (%BUILD-URI-AUTHORITY); the path (%BUILD-URI-PATH); the
   query after `?' (%BUILD-URI-QUERY); the fragment after `#', escaped
   (`That is “[#0-#20%\\#\\[\\]]”'). The uri field is ignored. An
   undescribed option is XPTY0004 (%OPTIONS-MAP-40, X45a), but the dropped
   `unc-path', which this implementation recognizes with no effect and a
   warning, refused under DOM:*STRICT-READINGS* (+RECOGNIZED-DROPPED-OPTIONS+;
   internal record of 2026-11-16, decision of 2026-11-16): QT4 fn-build-uri-020 / -023 pass it."
  (%options-map-40 options "build-uri" "fn:build-uri")
  (let* ((parts (if (and (consp parts) (null (cdr parts))) (car parts) parts))
         (scheme (%uri-field-string parts "scheme"))
         (hierarchical-field (xm:map-lookup parts "hierarchical"))
         (known (%scheme-known-as scheme))
         ;; `A URI is considered to be non-hierarchical if either the
         ;; hierarchical field is present with the value false or if the
         ;; scheme is known to be non-hierarchical.'
         (non-hierarchical (or (eq known :non-hierarchical)
                               (and hierarchical-field
                                    (not (effective-boolean-value hierarchical-field)))))
         (query (%build-uri-query parts))
         (fragment (%uri-field-string parts "fragment")))
    (with-output-to-string (out)
      (when scheme
        (write-string scheme out)
        ;; The draft's sentence for the colon alone names a scheme `known
        ;; to be non-hierarchical'; QT4 fn-build-uri-008 expects it for any
        ;; NON-HIERARCHICAL URI — `querty' with hierarchical false is
        ;; `querty:abc' — which is also the only reading under which
        ;; build-uri undoes parse-uri. The corpus's reading is taken.
        (write-string (if non-hierarchical ":" "://") out))
      (let ((authority (%build-uri-authority parts scheme options)))
        (when authority (write-string authority out)))
      (write-string (%build-uri-path parts non-hierarchical) out)
      (when query (write-char #\? out) (write-string query out))
      (when fragment
        (write-char #\# out)
        (write-string (%uri-escape-exclusively fragment " %#[]") out)))))
