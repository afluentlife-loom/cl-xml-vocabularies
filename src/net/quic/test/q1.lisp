;;;; quic/test/q1.lisp — Q1: the primitives against the RFCs' own examples,
;;;; read from specs/ as the RFCs print them, so no vector is copied by hand
;;;; and none can be mistyped here:
;;;;   RFC 9000 §A.1 (variable-length integers), §A.2 and §A.3 (packet
;;;;     numbers), from its prose;
;;;;   RFC 5869's HKDF test cases;
;;;;   RFC 8439 §2.3.2 (the ChaCha20 block) and RFC 8439 §2.8.2 (the AEAD);
;;;;   RFC 9001 §5.2's salt and §5.8's Retry secret, against the constants
;;;;     the source holds; and its Appendix A, every key, mask and packet;
;;;; and every RFC section the source cites exists.

(in-package #:cl-selvedge-quic-test)

(defvar *results* '())

(defvar *booking* nil
  "While true, the FINDING a failure of CHECK is booked to (internal record of 2026-12-17): the
failure is said with its finding and counted :BOOKED in *RESULTS*, neither
passed nor failed, so the gate shows it in its booked column. A check that
passes counts as passed. Bound only around cells an open finding names.")

(defun check (name expected got)
  (let ((ok (equalp expected got)))
    ;; a failure while *BOOKING* names an open finding is booked to it
    (push (cond (ok t) (*booking* :booked) (t nil)) *results*)
    (format t "~&  ~:[~:[x~;b~]~;+~*~]  ~a~:[~%       expected ~a~%            got ~a~;~2*~]~%" ok *booking* name ok
            (if (typep expected '(vector (unsigned-byte 8))) (octets-hex expected) expected)
            (if (typep got '(vector (unsigned-byte 8))) (octets-hex got) got))
    (when (and (not ok) *booking*)
      (format t "       booked: ~a~%" *booking*))
    ok))

(defun terminations-during (thunk)
  "The number of SB-THREAD:TERMINATE-THREAD calls made, from any thread,
while THUNK runs. A stop must make none: SBCL runs a termination on top of
a foreign call, so one that lands while its thread is in malloc or free
(SB-BSD-SOCKETS mallocs and frees a sockaddr on every receive, and on every
send to an address) unwinds out of libmalloc with its lock held, and the
next thread to take that lock aborts the process (internal record of 2026-12-21 H1)."
  (let ((count 0)
        (lock (sb-thread:make-mutex :name "terminations-during")))
    (cl-xml-vocabularies/host:encapsulate 'sb-thread:terminate-thread 'terminations-during
                                          (lambda (terminate thread)
                                            (sb-thread:with-mutex (lock) (incf count))
                                            (funcall terminate thread)))
    (unwind-protect (funcall thunk)
      (cl-xml-vocabularies/host:unencapsulate 'sb-thread:terminate-thread 'terminations-during))
    count))

;;; ── Cells not run here (internal record of 2026-12-17) ──────────────────────────────────
;;; A cell whose program or host is absent is a SKIP: said, with its name and
;;; why, and counted (:SKIP in *RESULTS*), never passed and never silent. The
;;; gate's suites report the count beside pass and fail.

(defun skip (name reason)
  "The cell NAME not run here, for REASON: said, and counted as a skip."
  (push :skip *results*)
  (format t "~&  -  ~a: not run (~a)~%" name reason)
  :skip)

(defun program (name &rest more)
  "The path of the program NAME (or of the first of MORE that exists): where
Homebrew, MacPorts and /usr/local put it first, as on the Mac these cells were
grown on, else wherever PATH finds it (HARNESS-OS:FIND-PROGRAM, command -v's
answer in Lisp); NIL if none."
  (let ((found (or (find-if #'probe-file
                            (append more (loop for dir in '("/opt/homebrew/bin/" "/opt/local/bin/" "/usr/local/bin/")
                                               collect (concatenate 'string dir name))))
                   (os:find-program name))))
    (and found (uiop:native-namestring found))))

(defun openssl-3 ()
  "An OpenSSL of version 3 or later (TLS 1.3 in s_server and s_client, req's
-addext, verify's -verify_hostname), found as PROGRAM finds it; NIL if the one
found is older or LibreSSL (a Mac's /usr/bin/openssl), or there is none."
  (let ((openssl (program "openssl")))
    (and openssl
         (let ((version (ignore-errors (uiop:run-program (list openssl "version") :output :string))))
           (and version (cl-ppcre:scan "^OpenSSL [3-9]" version)))
         openssl)))

(defun live-network-p ()
  "True when the environment asks for the cells that reach servers on the
Internet (Apple's APNs): CXV_NET_LIVE set and not \"0\". The gate never sets
it, so no gate run touches the network."
  (let ((value (uiop:getenv "CXV_NET_LIVE")))
    (and value (plusp (length value)) (string/= value "0"))))

(defun mac-swift-p ()
  "True on a Mac with swiftc: where the interop clients (Network.framework's
QUIC, URLSession's HTTP/2) are compiled and run."
  (and (uiop:os-macosx-p) (program "swiftc") t))

(defun prose-matches (regex prose)
  "Every match of REGEX in PROSE, each its groups as a list."
  (let ((all '()))
    (cl-ppcre:do-scans (start end group-starts group-ends regex prose)
      (push (loop for i below (length group-starts)
                  collect (and (aref group-starts i) (subseq prose (aref group-starts i) (aref group-ends i))))
            all))
    (nreverse all)))

(defun integer-text (text) (parse-integer (remove #\, text)))

;;; ── RFC 9000 ────────────────────────────────────────────────────────

(defun check-semantic-forms ()
  "The semantic forms the tests read (specs/semantic/) are the ones the
transform makes from the RFCs there now, and account for them: a section
for every section, a figure for every figure."
  (check (format nil "the RFCs' semantic forms are current and account for their sources (~d RFCs)"
                 (length *rfcs*))
         '() (semantic-differences)))

(defun check-varints ()
  (let* ((prose (section-prose 9000 "a.1"))
         (examples (prose-matches "0x([0-9a-f]+) decodes to (?:the decimal value )?([0-9,]+)" prose))
         (also (prose-matches "as does the [a-z-]+ sequence 0x([0-9a-f]+)" prose)))
    (check "RFC 9000 §A.1 gives five sample encodings" 5 (+ (length examples) (length also)))
    (loop for (hex value) in examples
          do (check (format nil "0x~a decodes to ~a, and is how ~:*~a is encoded" hex value)
                    (list (integer-text value) (hex-octets hex))
                    (list (decode-varint (hex-octets hex)) (encode-varint (integer-text value)))))
    (loop for (hex) in also
          do (check (format nil "0x~a, a longer encoding, decodes to 37 too" hex)
                    37 (decode-varint (hex-octets hex))))))

(defun check-packet-numbers ()
  (let* ((encoding (section-prose 9000 "a.2"))
         (first (first (prose-matches "acknowledgment for packet 0x([0-9a-f]+) and is sending a packet with a number of 0x([0-9a-f]+).*? (\\d+) bits are required" encoding)))
         (second (first (prose-matches "sending a packet with a number of 0x([0-9a-f]+) uses the (\\d+)-bit encoding" encoding)))
         (decoding (first (prose-matches "packet number of 0x([0-9a-f]+), then a packet containing a (\\d+)-bit value of 0x([0-9a-f]+) will be decoded as 0x([0-9a-f]+)"
                                         (section-prose 9000 "a.3")))))
    (destructuring-bind (largest sending bits) first
      (check (format nil "RFC 9000 §A.2: 0x~a after 0x~a takes ~a bits" sending largest bits)
             (parse-integer bits) (* 8 (packet-number-length (parse-integer sending :radix 16)
                                                           (parse-integer largest :radix 16))))
      (destructuring-bind (sending bits) second
        (check (format nil "RFC 9000 §A.2: 0x~a after 0x~a takes ~a bits" sending largest bits)
               (parse-integer bits) (* 8 (packet-number-length (parse-integer sending :radix 16)
                                                             (parse-integer largest :radix 16))))))
    (destructuring-bind (largest bits truncated full) decoding
      (check (format nil "RFC 9000 §A.3: 0x~a after 0x~a is 0x~a" truncated largest full)
             (parse-integer full :radix 16)
             (decode-packet-number (parse-integer largest :radix 16) (parse-integer truncated :radix 16)
                                   (parse-integer bits))))))

;;; ── RFC 5869 and RFC 8439 ───────────────────────────────────────────

(defun check-hkdf ()
  (dolist (case '("A.1" "A.2" "A.3"))
    (flet ((value (name)
             ;; "salt = (0 octets)" is no octets
             (let ((value (statement 5869 case name)))
               (if (stringp value) (make-octets-0) value))))
      (let ((prk (hkdf-extract (value "salt") (value "IKM"))))
        (check (format nil "RFC 5869 §~a: HKDF-Extract and HKDF-Expand" case)
               (list (value "PRK") (value "OKM"))
               (list prk (hkdf-expand prk (value "info") (parse-integer (statement 5869 case "L")))))))))

(defun make-octets-0 () (make-array 0 :element-type '(unsigned-byte 8)))

(defun check-chacha20 ()
  (let ((key (statement 8439 "2.3.2" "Key"))
        (nonce (statement 8439 "2.3.2" "Nonce"))
        (counter (parse-integer (statement 8439 "2.3.2" "Block Count") :junk-allowed t)))
    (check "RFC 8439 §2.3.2: the state set up" (printed-state 8439 "2.3.2" "ChaCha state with the key setup")
           (selvedge-quic::chacha20-state key counter nonce))
    (check "RFC 8439 §2.3.2: the state after twenty rounds" (printed-state 8439 "2.3.2" "ChaCha state after 20 rounds")
           (selvedge-quic::chacha20-rounds (selvedge-quic::chacha20-state key counter nonce)))
    (check "RFC 8439 §2.3.2: the serialized block" (dump 8439 "2.3.2" "Serialized Block")
           (chacha20-block key counter nonce)))
  (flet ((at (label) (dump 8439 "2.8.2" label)))
    (let* ((sealed (aead-seal :chacha20-poly1305 (at "Key") (octets (at "32-bit fixed-common part") (at "IV"))
                              (at "AAD") (at "Plaintext")))
           (ciphertext (at "Ciphertext")))
      (check "RFC 8439 §2.8.2: AEAD_CHACHA20_POLY1305's ciphertext" ciphertext (subseq sealed 0 (length ciphertext)))
      (check "RFC 8439 §2.8.2: and its tag" (at "Tag") (subseq sealed (length ciphertext))))))

;;; ── RFC 9001 ────────────────────────────────────────────────────────

(defun dcid ()
  "Appendix A's client-chosen Destination Connection ID, from its prose."
  (hex-octets (aref (nth-value 1 (cl-ppcre:scan-to-strings "(?i)connection ID of 0x([0-9a-f]+)"
                                                           (section-prose 9001 "appendix.a")))
                    0)))

(defun check-constants ()
  (check "RFC 9001 §5.2: the initial salt the source holds is the RFC's"
         (statement 9001 "5.2" "initial_salt" :figure 1) selvedge-quic::+initial-salt+)
  (let ((secret (hex-octets (aref (nth-value 1 (cl-ppcre:scan-to-strings "0x([0-9a-f]{64}) as the secret"
                                                                         (section-prose 9001 "5.8")))
                                  0))))
    (check "RFC 9001 §5.8: the Retry key and nonce the source holds derive from the RFC's secret"
           (list (hkdf-expand-label secret "quic key" (make-octets-0) 16)
                 (hkdf-expand-label secret "quic iv" (make-octets-0) 12))
           (list selvedge-quic::+retry-integrity-key+ selvedge-quic::+retry-integrity-nonce+))))

(defun keys-list (keys)
  (list (packet-keys-key keys) (packet-keys-iv keys) (packet-keys-hp keys)))

(defun check-initial-keys ()
  (multiple-value-bind (initial client server) (initial-secrets (dcid))
    (check "RFC 9001 §A.1: initial_secret" (statement 9001 "a.1" "initial_secret" :figure 1) initial)
    (loop for (name secret figure) in (list (list "client" client 2) (list "server" server 3))
          do (flet ((at (statement-name) (statement 9001 "a.1" statement-name :figure figure)))
               (check (format nil "RFC 9001 §A.1: the ~a's secret, key, iv and hp" name)
                      (list (at (format nil "~a_initial_secret" name)) (at "key") (at "iv") (at "hp"))
                      (cons secret (keys-list (derive-packet-keys secret))))))))

(defun check-initial-packet (name section keys-of padded-to packet-number)
  "Section SECTION's example (its figures: the frames, the unprotected
header, the protection steps, the protected packet)."
  (let* ((frames (figure-octets 9001 section 1))
         (payload (if padded-to (octets frames (selvedge-quic::make-octets (- padded-to (length frames)))) frames))
         (header (figure-octets 9001 section 2))
         (packet (figure-octets 9001 section 4))
         (keys (multiple-value-bind (initial client server) (initial-secrets (dcid))
                 (declare (ignore initial))
                 (derive-packet-keys (funcall keys-of client server)))))
    (check (format nil "RFC 9001 §~:@(~a~): the ~a's header protection mask" section name)
           (statement 9001 section "mask" :figure 3 :last t)
           (header-protection-mask keys (statement 9001 section "sample" :figure 3)))
    (check (format nil "RFC 9001 §~:@(~a~): the ~a's protected packet" section name)
           packet (protect-packet keys header payload packet-number))
    (multiple-value-bind (pn-offset end) (long-header-pn-offset packet)
      (multiple-value-bind (got-header got-payload got-number)
          (unprotect-packet keys packet pn-offset :end end)
        (check (format nil "RFC 9001 §~:@(~a~): and unprotected, its header, payload and packet number" section)
               (list header payload packet-number) (list got-header got-payload got-number))))))

(defun check-retry ()
  (let ((packet (figure-octets 9001 "a.4" 1)))
    (check "RFC 9001 §A.4: the Retry packet's integrity tag"
           (subseq packet (- (length packet) 16))
           (retry-integrity-tag (dcid) (subseq packet 0 (- (length packet) 16))))))

(defun check-chacha20-short-header ()
  "RFC 9001 §A.5's example (its figures: the derivation, the protection
steps, the header protection, the packet)."
  (flet ((at (figure name) (statement 9001 "a.5" name :figure figure)))
    (let* ((keys (derive-packet-keys (at 1 "secret") :chacha20-poly1305))
           (pn (parse-integer (at 2 "pn") :junk-allowed t))
           (header (at 2 "unprotected header"))
           (plaintext (at 2 "payload plaintext"))
           (packet (at 4 "packet")))
      (check "RFC 9001 §A.5: ChaCha20-Poly1305's key, iv, hp and ku"
             (list (at 1 "key") (at 1 "iv") (at 1 "hp") (at 1 "ku"))
             (append (keys-list keys) (list (packet-keys-ku keys))))
      (check "RFC 9001 §A.5: the nonce" (at 2 "nonce") (packet-nonce (packet-keys-iv keys) pn))
      (check "RFC 9001 §A.5: the sealed payload" (at 2 "payload ciphertext")
             (subseq (protect-packet keys header plaintext pn) (length header)))
      (check "RFC 9001 §A.5: the mask" (at 3 "mask") (header-protection-mask keys (at 3 "sample")))
      (check "RFC 9001 §A.5: the smallest protected packet" packet (protect-packet keys header plaintext pn))
      (check "RFC 9001 §A.5: and unprotected"
             (list plaintext pn)
             (multiple-value-bind (got-header payload number) (unprotect-packet keys packet 1 :largest-pn (1- pn))
               (declare (ignore got-header))
               (list payload number))))))

;;; ── Citations ───────────────────────────────────────────────────────

(defun citation-sites (&optional (system "cl-xml-vocabularies/net-quic"))
  "Every \"§N\" in SYSTEM's source (src/), as (:file :line :rfc :section):
RFC the one named just before it on its line, or wrapped there (\"RFC\"
ending the line before, its number beginning this one), else the one its
file's ;;;; header names, if it names exactly one."
  (let ((sites '()))
    (dolist (file (directory (merge-pathnames "src/*.lisp" (system-directory system))) (nreverse sites))
      (let* ((lines (uiop:read-file-lines file :external-format :utf-8))
             (header-rfcs (remove-duplicates
                           (loop for line in lines
                                 while (uiop:string-prefix-p ";;;;" line)
                                 append (mapcar #'parse-integer
                                                (cl-ppcre:all-matches-as-strings "(?<=RFC )\\d+" line)))))
             (file-rfc (and (= (length header-rfcs) 1) (first header-rfcs))))
        (loop for line in lines
              for previous = "" then before-line
              for before-line = line
              for number from 1
              do (cl-ppcre:do-scans (start end group-starts group-ends "§([0-9A-Za-z]+(?:\\.[0-9]+)*)" line)
                   (let* ((before (subseq line (max 0 (- start 40)) start))
                          (named (or (car (last (cl-ppcre:all-matches-as-strings "(?<=RFC )\\d+" before)))
                                     (and (cl-ppcre:scan "RFC\\s*$" previous)
                                          (cl-ppcre:register-groups-bind (n) ("^[\\s;]*(\\d+)\\s*$" before) n)))))
                     (push (list :file (format nil "src/~a" (file-namestring file)) :line number
                                 :rfc (if named (parse-integer named) file-rfc)
                                 :section (subseq line (aref group-starts 0) (aref group-ends 0)))
                           sites))))))))

(defun follow-href (href)
  "Follow HREF, \"specs/rfcNNNN.xml#xpointer(...)\", as a reader would: open
the document it names and resolve its pointer there. The node it leads to."
  (let* ((hash (position #\# href))
         (rfc (parse-integer (cl-ppcre:scan-to-strings "\\d+" (subseq href 0 hash))))
         (node (xp:resolve-pointer-string (subseq href (1+ hash)) (spec-document rfc))))
    (if (listp node) (first node) node)))

(defun link-text (node rfc)
  "The text a link to NODE, a section of RFC (its element, or its HTML
anchor), leads a reader to: the section's own text, white space normalised.
In XML a cross-reference reads as the RFC renders it (its derivedContent,
\"Section 2.4\", \"[CHACHA]\"), not as the empty element it is."
  (string-left-trim ". "
                    (xpath "normalize-space(.)"
                           (if (xml-p rfc)
                               (xpath "string-join((name, * except (name, section))
                                                   ! string-join(.//(text()[not(ancestor::xref)] | xref)
                                                                 ! (if (. instance of element()) then string(@derivedContent)
                                                                    else string(.)), ''),
                                                   ' ')"
                                      node)
                               (xpath "let $next := (following::*:a[@class = 'selflink'])[1]
                                       return string-join(following::text()[empty($next) or . << $next]
                                                                           [not(ancestor::*:span[@class = 'grey'])], '')"
                                      node)))))

(defun write-citation-index (sites path &optional (system "cl-xml-vocabularies/net-quic") (prefix ""))
  "SITES, SYSTEM's, as an XLink document at PATH: a simple link for each
citation, its href the section in specs/ (an XPointer into the RFC's
document; PREFIX before it, the way from PATH's directory to quic/), its
title the section's, and where it is cited and the RFC Editor's page beside
it."
  (flet ((escape (string)
           (cl-ppcre:regex-replace-all "\"" (cl-ppcre:regex-replace-all "<" (cl-ppcre:regex-replace-all "&" string "&amp;") "&lt;")
                                       "&quot;")))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
      (format out "<!-- Every RFC section the source of ~a cites, as a link to its text: written by~%     Q1's CHECK-CITATIONS (quic/test/q1.lisp), which follows every href. Do not edit. -->~%" system)
      (format out "<citations xmlns:xlink=\"http://www.w3.org/1999/xlink\">~%")
      (dolist (site sites)
        (let ((rfc (getf site :rfc)) (section (getf site :section)))
          (format out "  <citation xlink:type=\"simple\" xlink:href=\"~a\" xlink:title=\"~a\"~%            file=\"~a\" line=\"~d\" rfc=\"~d\" section=\"~a\" web=\"~a\"/>~%"
                  (escape (concatenate 'string prefix (section-href rfc section)))
                  (escape (format nil "RFC ~d §~a ~a" rfc section (section-title rfc section)))
                  (getf site :file) (getf site :line) rfc section (escape (section-web rfc section)))))
      (format out "</citations>~%"))
    path))

(defun check-citations (&optional (system "cl-xml-vocabularies/net-quic"))
  "Every citation in SYSTEM's source is a link that leads to its text: each
names an RFC (just before it on its line, else the one its file's ;;;;
header names), and its href, followed (the RFC's document in specs/, the
XPointer resolved), reaches a section whose text is not empty. The links
are written as an XLink document, SYSTEM's citations.xml, and that is
checked as XLink."
  (let* ((sites (citation-sites system))
         (index (merge-pathnames "citations.xml" (system-directory system)))
         (broken (loop for site in sites
                       for rfc = (getf site :rfc)
                       unless (and rfc (gethash (canonical-number rfc (getf site :section)) (spec-sections rfc))
                                   (plusp (length (handler-case
                                                      (link-text (follow-href (section-href rfc (getf site :section))) rfc)
                                                    (error () "")))))
                         collect (format nil "~a:~d §~a~@[ (RFC ~d)~]" (getf site :file) (getf site :line)
                                         (getf site :section) rfc))))
    ;; A check of nothing passes vacuously: the source does cite.
    (check "the source's citations are found" t (> (length sites) 20))
    (check (format nil "every citation in the source leads to its text (~d citations, ~d sections)"
                   (length sites)
                   (length (remove-duplicates sites :test #'equal
                                                    :key (lambda (s) (list (getf s :rfc) (getf s :section))))))
           '() broken)
    (write-citation-index (remove-if (lambda (site) (member (format nil "~a:~d §~a~@[ (RFC ~d)~]" (getf site :file)
                                                                    (getf site :line) (getf site :section) (getf site :rfc))
                                                            broken :test #'string=))
                                     sites)
                          index system (if (string= system "cl-xml-vocabularies/net-quic") "" "../quic/"))
    (check "citations.xml, the links, is XLink without violations" '()
           (mapcar #'princ-to-string
                   (xl:xlink-violations-in-tree (nav:parse-xml (uiop:read-file-string index :external-format :utf-8)))))))

(defun cite (citation &key (stream *standard-output*) (length 1200))
  "Follow CITATION, \"RFC 9001 §5.4.4\", and show the reader where it leads:
the section's title, its link in specs/, its page at the RFC Editor, and
its text (the first LENGTH characters)."
  (multiple-value-bind (match groups) (cl-ppcre:scan-to-strings "RFC\\s*(\\d+)\\s*§\\s*([0-9A-Za-z.]+)" citation)
    (unless match (error "~s is not a citation like \"RFC 9001 §5.4.4\"." citation))
    (let* ((rfc (parse-integer (aref groups 0)))
           (section (string-right-trim "." (aref groups 1)))
           (href (section-href rfc section))
           (text (link-text (follow-href href) rfc)))
      (format stream "~&RFC ~d §~a ~a~%  ~a~%  ~a~%~%~a~:[~;…~]~%"
              rfc section (section-title rfc section) href (section-web rfc section)
              (subseq text 0 (min length (length text))) (> (length text) length))
      href)))

;;; ── Run ─────────────────────────────────────────────────────────────

(defun run ()
  "Q1. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-semantic-forms #'check-varints #'check-packet-numbers #'check-hkdf #'check-chacha20
                      #'check-constants #'check-initial-keys
                      (lambda () (check-initial-packet "client Initial" "a.2" (lambda (client server) (declare (ignore server)) client) 1162 2))
                      (lambda () (check-initial-packet "server Initial" "a.3" (lambda (client server) (declare (ignore client)) server) nil 1))
                      #'check-retry #'check-chacha20-short-header #'check-citations
                      ;; wycheproof.lisp, loaded after this file
                      (lambda () (funcall 'check-wycheproof))))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
