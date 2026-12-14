;;;; tools/fn40-unicode-tables.lisp — generate src/fn/fn40-unicode-tables.lisp
;;;; and src/dom/html5-character-references.lisp
;;;; from the Unicode 15.1.0 UCD files and WHATWG's entities.json. Driven by
;;;; tools/fn40-unicode-tables.sh, which fetches and hash-checks the sources.
;;;;
;;;; WHAT IS READ, AND NOTHING ELSE (afl-f4, 2026-10-11):
;;;;   GraphemeBreakProperty.txt   the Grapheme_Cluster_Break value of every
;;;;                               codepoint that is not Other
;;;;   emoji-data.txt              Extended_Pictographic (UAX #29 GB11)
;;;;   DerivedCoreProperties.txt   Indic_Conjunct_Break (UAX #29 GB9c, new in
;;;;                               15.1 — the rule SBCL's own segmenter lacks)
;;;;   entities.json               HTML's named character references
;;;;   multipage/xhtml.html        HTML Standard §14.2's public identifiers and the DTD
;;;;                               (a data: URL) they name — checked to declare
;;;;                               exactly entities.json's references (the x86-64 Linux machine E
;;;;                               queue, 2026-10-15)
;;;; Every UCD line has the one shape `CP[..CP] ; VALUE [; VALUE2] # comment',
;;;; so one line reader serves all three. entities.json is one key per line,
;;;; machine-written; each key's "codepoints" array is read, and the key count
;;;; is ASSERTED against the 2231 the retrieval had, so a reshaped file is a
;;;; refusal rather than a short table.
;;;;
;;;; Standalone: no ASDF system is loaded, so the generator runs where the
;;;; engine does not build.

(defpackage #:fn40-unicode-tables
  (:use #:cl)
  (:export #:emit))

(in-package #:fn40-unicode-tables)

(defun read-lines (path)
  "PATH's lines, read as UTF-8 — or as Latin-1 when they are not: UCD 3.1's
   CaseFolding-3.txt has a Latin-1 comment (its data is ASCII)."
  (flet ((lines (format)
           (with-open-file (in path :external-format format)
             (loop for line = (read-line in nil) while line collect line))))
    (handler-case (lines :utf-8)
      (sb-int:stream-decoding-error () (lines :latin-1)))))

(defun trim (s) (string-trim '(#\Space #\Tab) s))

(defun ucd-rows (path)
  "Each data line of a UCD file as (START END FIELD1 FIELD2-or-NIL)."
  (loop for line in (read-lines path)
        for body = (trim (subseq line 0 (or (position #\# line) (length line))))
        when (plusp (length body))
          collect (let* ((fields (loop with start = 0
                                       for semi = (position #\; body :start start)
                                       collect (trim (subseq body start semi))
                                       while semi do (setf start (1+ semi))))
                         (cps (first fields))
                         (dots (search ".." cps))
                         (lo (parse-integer cps :end dots :radix 16))
                         (hi (if dots (parse-integer cps :start (+ dots 2) :radix 16) lo)))
                    (list lo hi (second fields) (third fields)))))

(defun keyword-of (value)
  "UCD value spelling -> keyword: Regional_Indicator -> :REGIONAL-INDICATOR."
  (intern (substitute #\- #\_ (string-upcase value)) :keyword))

(defun coalesce (rows)
  "ROWS (START END CLASS) sorted, adjacent ranges of one class merged."
  (let ((out '()))
    (dolist (r (sort (copy-list rows) #'< :key #'first) (nreverse out))
      (let ((prev (first out)))
        (if (and prev (eq (third prev) (third r)) (= (1+ (second prev)) (first r)))
            (setf (second prev) (second r))
            (push (copy-list r) out))))))

(defun gcb-rows (dir)
  (coalesce (loop for (lo hi v) in (ucd-rows (merge-pathnames "GraphemeBreakProperty-15.1.0.txt" dir))
                  collect (list lo hi (keyword-of v)))))

(defun extpict-rows (dir)
  (coalesce (loop for (lo hi v) in (ucd-rows (merge-pathnames "emoji-data-15.1.0.txt" dir))
                  when (string= v "Extended_Pictographic")
                    collect (list lo hi t))))

(defun incb-rows (dir)
  (coalesce (loop for (lo hi v v2) in (ucd-rows (merge-pathnames "DerivedCoreProperties-15.1.0.txt" dir))
                  when (string= v "InCB")
                    collect (list lo hi (keyword-of v2)))))

(defun entity-rows (dir)
  "(NAME CODEPOINT...) for every key of entities.json, NAME without its
   leading & and trailing ;. The legacy no-semicolon keys name the same
   characters as their ;-twins and collapse onto them."
  (let ((h (make-hash-table :test #'equal)) (keys 0))
    (dolist (line (read-lines (merge-pathnames "whatwg-entities-2026-10-11.json" dir)))
      (let ((amp (search "\"&" line)))
        (when amp
          (incf keys)
          (let* ((close (position #\" line :start (1+ amp)))
                 (name (string-right-trim ";" (subseq line (+ amp 2) close)))
                 (open (position #\[ line))
                 (shut (position #\] line))
                 (cps (with-input-from-string (s (substitute #\Space #\, (subseq line (1+ open) shut)))
                        (loop for x = (read s nil) while x collect x)))
                 (old (gethash name h)))
            (when (and old (not (equal old cps)))
              (error "entities.json: ~A names two strings, ~S and ~S" name old cps))
            (setf (gethash name h) cps)))))
    (unless (= keys 2231)
      (error "entities.json: ~D keys, expected the retrieval's 2231" keys))
    (sort (loop for k being the hash-keys of h using (hash-value v) collect (cons k v))
          #'string< :key #'first)))

(defun base64-octets (string)
  "STRING (RFC 4648 base64; padding and any other character skipped) as
   an octet vector."
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
        (bits 0) (nbits 0)
        (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for c across string
          for v = (position c alphabet)
          when v
            do (setf bits (logior (ash bits 6) v)) (incf nbits 6)
               (when (>= nbits 8)
                 (decf nbits 8)
                 (vector-push-extend (ldb (byte 8 nbits) bits) out)
                 (setf bits (ldb (byte nbits 0) bits))))
    out))

(defun percent-decoded (string)
  "STRING with each %XX replaced by the character it encodes (ASCII only:
   what a data: URL's base64 payload escapes)."
  (with-output-to-string (s)
    (loop with i = 0 while (< i (length string))
          do (if (char= (char string i) #\%)
                 (progn (write-char (code-char (parse-integer string :start (1+ i) :end (+ i 3) :radix 16)) s)
                        (incf i 3))
                 (progn (write-char (char string i) s) (incf i))))))

(defun char-refs-expanded (string)
  "STRING with each character reference &#xH; / &#D; replaced by its
   character — what XML 1.0 §4.5 does to an EntityValue at declaration, and
   §4.4.2 again to the replacement text at reference."
  (with-output-to-string (s)
    (loop with i = 0 while (< i (length string))
          do (let ((semi (and (< (1+ i) (length string))
                              (char= (char string i) #\&) (char= (char string (1+ i)) #\#)
                              (position #\; string :start i))))
               (if semi
                   (let ((hex (char-equal (char string (+ i 2)) #\x)))
                     (write-char (code-char (parse-integer string :start (+ i (if hex 3 2)) :end semi
                                                                  :radix (if hex 16 10)))
                                 s)
                     (setf i (1+ semi)))
                   (progn (write-char (char string i) s) (incf i)))))))

(defun whatwg-xml-entities (dir)
  "WHATWG HTML Standard §14.2 `Parsing XML documents', from the retrieved page:
   (values PUBLIC-IDS DTD-ROWS). PUBLIC-IDS are the list's <code> items, in
   order; DTD-ROWS (NAME CODEPOINT...) the declarations of the DTD the
   `URL given by this link' holds (a data: URL, base64), each value's
   character references expanded twice — at declaration and at reference —
   so `&#x26;#x26;' is `&'. The list is ASSERTED to hold the eleven
   identifiers the retrieval had, so a reshaped page is a refusal."
  (let* ((page (with-open-file (in (merge-pathnames "whatwg-xhtml-2026-10-15.html" dir)
                                   :external-format :utf-8)
                 (let ((s (make-string (file-length in))))
                   (subseq s 0 (read-sequence s in)))))
         (anchor (or (search ">the URL given by this link<" page)
                     (error "WHATWG page: the public-identifier link is gone")))
         (href (+ (search "href=" page :from-end t :end2 anchor) 5))
         (url (subseq page href anchor))
         (payload (subseq url (1+ (position #\, url))))
         (dtd (sb-ext:octets-to-string (base64-octets (percent-decoded payload)) :external-format :utf-8))
         (ul (search "<ul class=brief>" page :start2 anchor))
         (ul-end (search "</ul>" page :start2 ul))
         (ids (loop with k = ul
                    for open = (search "<code>" page :start2 k :end2 ul-end)
                    while open
                    collect (let ((close (search "</code>" page :start2 open)))
                              (setf k close)
                              (subseq page (+ open 6) close))))
         (rows (loop with k = 0
                     for decl = (search "<!ENTITY " dtd :start2 k)
                     while decl
                     collect (let* ((name-end (position #\Space dtd :start (+ decl 9)))
                                    (q1 (position #\" dtd :start name-end))
                                    (q2 (position #\" dtd :start (1+ q1))))
                               (setf k q2)
                               (cons (subseq dtd (+ decl 9) name-end)
                                     (map 'list #'char-code
                                          (char-refs-expanded
                                           (char-refs-expanded (subseq dtd (1+ q1) q2)))))))))
    (unless (= (length ids) 11)
      (error "WHATWG page: ~D public identifiers, expected the retrieval's 11" (length ids)))
    (values ids rows)))

(defun write-ranges (out name doc rows &key (value t))
  (format out "~%(defparameter ~A~%  #(" name)
  (loop for (lo hi class) in rows
        for i from 0
        do (cond ((zerop i))
                 ((zerop (mod i 4)) (format out "~%    "))
                 (t (write-char #\Space out)))
           (if value
               (format out "#x~X #x~X ~(~S~)" lo hi class)
               (format out "#x~X #x~X" lo hi)))
  (format out ")~%  ~S)~%" doc))

(defun emit (dir path dom-path)
  "Write PATH (the Unicode tables, for fn:graphemes) and DOM-PATH (HTML's
   named character references and the public identifiers that select them,
   for the XML reader and fn:char). The references moved to the DOM layer
   on 2026-10-15 (the x86-64 Linux machine E queue): the reader below fn needs them, and one
   table serves both."
  (let ((gcb (gcb-rows dir)) (pict (extpict-rows dir))
        (incb (incb-rows dir)) (ents (entity-rows dir)))
    (multiple-value-bind (ids dtd-rows) (whatwg-xml-entities dir)
      ;; The DTD the public identifiers name and entities.json must be ONE
      ;; table: a disagreement is a refusal, not a choice.
      (unless (equal ents (sort (copy-list dtd-rows) #'string< :key #'first))
        (error "WHATWG: entities.json's ~D names and the XML DTD's ~D declarations differ"
               (length ents) (length dtd-rows)))
      (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
        (format out ";;;; fn40-unicode-tables.lisp — GENERATED FILE, DO NOT HAND-EDIT.
;;;;
;;;; Re-generate with: tools/fn40-unicode-tables.sh, which fetches its
;;;; sources and refuses any whose SHA-256 is not the pinned one, and writes
;;;; src/dom/html5-character-references.lisp beside this file.
;;;;
;;;;   Unicode 15.1.0 GraphemeBreakProperty.txt, emoji-data.txt and
;;;;   DerivedCoreProperties.txt — UAX #29's extended grapheme cluster
;;;;   properties, for F&O 4.0 fn:graphemes.
;;;;
;;;; Each range table is a flat simple-vector, sorted: START END CLASS
;;;; triples (or START END pairs for a boolean property), for a binary
;;;; search. ~D Grapheme_Cluster_Break ranges, ~D Extended_Pictographic,
;;;; ~D Indic_Conjunct_Break.

(in-package #:cl-xml-vocabularies/fn)
" (length gcb) (length pict) (length incb))
        (write-ranges out "+grapheme-cluster-break-ranges+"
                      "Unicode 15.1.0 Grapheme_Cluster_Break: START END CLASS, every codepoint
   in no range being Other." gcb)
        (write-ranges out "+extended-pictographic-ranges+"
                      "Unicode 15.1.0 Extended_Pictographic: START END pairs." pict :value nil)
        (write-ranges out "+indic-conjunct-break-ranges+"
                      "Unicode 15.1.0 Indic_Conjunct_Break: START END CLASS (:consonant,
   :extend or :linker), every codepoint in no range being None." incb))
      (with-open-file (out dom-path :direction :output :if-exists :supersede :external-format :utf-8)
        (format out ";;;; html5-character-references.lisp — GENERATED FILE, DO NOT HAND-EDIT.
;;;;
;;;; Re-generate with: tools/fn40-unicode-tables.sh, which fetches its
;;;; sources and refuses any whose SHA-256 is not the pinned one:
;;;;   https://html.spec.whatwg.org/entities.json, retrieved 2026-10-11 —
;;;;     HTML's named character references;
;;;;   https://html.spec.whatwg.org/multipage/xhtml.html, retrieved
;;;;     2026-10-15 — HTML Standard §14.2 `Parsing XML documents': the public
;;;;     identifiers that \"all correspond to the URL given by this link\",
;;;;     a DTD declaring those references. The generator decodes that DTD
;;;;     and refuses unless it declares exactly entities.json's names with
;;;;     exactly its characters.
;;;; ~D names; ~D public identifiers.
;;;;
;;;; From the HTML Standard. Copyright © WHATWG (Apple, Google, Mozilla,
;;;; Microsoft). The Standard is licensed under a Creative Commons
;;;; Attribution 4.0 International License, and \"To the extent portions of
;;;; it are incorporated into source code, such portions in the source code
;;;; are licensed under the BSD 3-Clause License instead\":
;;;;
;;;; Redistribution and use in source and binary forms, with or without
;;;; modification, are permitted provided that the following conditions are
;;;; met:
;;;; 1. Redistributions of source code must retain the above copyright
;;;;    notice, this list of conditions and the following disclaimer.
;;;; 2. Redistributions in binary form must reproduce the above copyright
;;;;    notice, this list of conditions and the following disclaimer in the
;;;;    documentation and/or other materials provided with the distribution.
;;;; 3. Neither the name of the copyright holder nor the names of its
;;;;    contributors may be used to endorse or promote products derived from
;;;;    this software without specific prior written permission.
;;;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS \"AS
;;;; IS\" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED
;;;; TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A
;;;; PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
;;;; HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
;;;; SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED
;;;; TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
;;;; PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
;;;; LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
;;;; NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;;;; SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
;;;;
;;;; Changes: the JSON's names and codepoints written as a Lisp table, the
;;;; legacy unterminated names (each repeating a `;' name) collapsed onto
;;;; their twins; the identifier list copied as a Lisp list.

(in-package #:cl-xml-vocabularies/dom)
" (length ents) (length ids))
        (format out "~%(defparameter +html5-character-references+~%  '(")
        (loop for (name . cps) in ents
              for i from 0
              do (when (plusp i) (format out "~%    "))
                 (format out "(~S~{ ~D~})" name cps))
        (format out ")~%  ~S)~%"
                "WHATWG's named character references as (NAME CODEPOINT...), NAME
   without the leading & and the trailing ; — the spelling fn:char takes.")
        (format out "~%(defparameter +whatwg-entity-public-ids+~%  '(")
        (loop for id in ids
              for i from 0
              do (when (plusp i) (format out "~%    "))
                 (format out "~S" id))
        (format out ")~%  ~S)~%"
                "HTML Standard §14.2's public identifiers, in the Standard's order: a document
   whose DOCTYPE names one of these has the references above as its
   external subset's entity declarations (PUBLIC-DTD-ENTITY-REPLACEMENT)."))
      (format t "~&wrote ~A: ~D gcb, ~D pict, ~D incb~%wrote ~A: ~D names, ~D public ids~%"
              path (length gcb) (length pict) (length incb) dom-path (length ents) (length ids)))))

;;; ── The Unicode Character Database per version ─────────────────────────────
;;;
;;; EMIT-UCD, the per-version table sets (U1, 2026-10-22), moved to
;;; tools/ucd-tables.lisp (internal record of 2026-12-08 slice 1, decisions of 2026-12-08, 2026-12-08): ONE
;;; generator of every version's Unicode tables, beside the owned version's.
;;; tools/fn40-unicode-tables.sh called it there (UCD-TABLES:COMPILE-VERSION)
;;; until internal record of 2026-12-08 slice 3 removed the in-repo sets; an older version is now
;;; a pack, built by tools/ucd-tables.sh pack.
