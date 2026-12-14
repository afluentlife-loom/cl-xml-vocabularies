;;;; tools/spec-continuity.lisp — does an anchor citation of a moving draft
;;;; still refer to the same section in a later revision? (internal record of 2026-11-04)
;;;;
;;;; WHY. internal record of 2026-11-01 re-cited every 4.0 § citation of the seven QT4 drafts by
;;;; anchor, because a number names whatever the next draft puts there. An
;;;; anchor is steadier, not stable: at 28 October 2026 50 of the anchors
;;;; cited were gone and 61 retitled, and those 111 citations were held at the
;;;; revision their writer read. David, 2026-11-04: "Ideally names should
;;;; reflect a stable anchor so the check between versions is cheap. In the
;;;; absence of that a fuller text examination would be required to confirm
;;;; continuity of reference but both options are possible particularly when
;;;; we have a moving target."
;;;;
;;;; TWO TIERS, both kept. (CONTINUITY KEY ANCHOR FROM-REV TO-REV):
;;;;   tier 1, cheap: ANCHOR is in both revisions with the same verbatim title
;;;;     (spec-queries :section-titles) => :continuous, no section text read;
;;;;   tier 2, text: the anchor is retitled or gone, so the section's OWN text
;;;;     (spec-queries :section-blocks: its blocks, its heading and its
;;;;     subsections left out; the subsections are listed either way) is
;;;;     compared, and a gone anchor's successor is searched for among
;;;;     TO-REV's sections.
;;;; Every answer carries its evidence: the measure, both titles, the
;;;; successor's anchor, and the text that changed. Never a bare score.
;;;;
;;;; THE MEASURE. TF-IDF cosine over the own text's words, the IDF over
;;;; TO-REV's sections, so the template words of F&O's function sections weigh
;;;; little. A section continues as its MUTUAL STRICT NEAREST NEIGHBOUR: the
;;;; later section is the earlier one's best match among all of the later
;;;; revision's sections, strictly, and the earlier one is the later one's
;;;; best match among all of the earlier revision's, strictly.
;;;;
;;;; WHY NOT A THRESHOLD ON THE SCORE, measured (internal record of 2026-11-04 S1) over the 19
;;;; pairs of held revisions of the seven drafts: 5,586 title-stable sections
;;;; with own text on both sides. Two DIFFERENT sections reach cosine 1.000:
;;;; twins whose own text is word for word the same (XDM's const-psvi-*
;;;; accessors, Serialization's *_ITEM-SEPARATOR parameters, XSLT's
;;;; backwards-2.0 and backwards-3.0). So the unrelated distribution's ceiling
;;;; is 1.000, and no cosine separates. Its LEAD does: a section both
;;;; revisions have, taken as another's continuation, never leads that
;;;; other's best match (its ceiling is 0.000, the twins' ties), while a
;;;; title-stable section leads its nearest other by a median 0.435. So the
;;;; measured threshold for :continuous is a strict lead, both ways.
;;;;   The controls (CONTROLS, re-measured by CHECK). Title-stable sections
;;;;   read continuous 5,532 times of 5,586. The 54 others are twin ties
;;;;   (42), sections whose text went to a new anchor (6), and XSLT sections
;;;;   restructured between 15 September and 13 October (6: pattern-syntax,
;;;;   result-trees, serialization).
;;;;   Sections both revisions have read as another's continuation 0 times.
;;;;   The KNOWN-MOVED controls, read: XSLT's #shallow-copy, whose node-by-
;;;;   node rules went to #id-shallow-copy-xnode, and XPath's and XQuery's
;;;;   #id-record-test, whose definitions went to #id-simple-record-types.
;;;;   They are title-stable, so tier 1 accepts them; tier 2 reads them
;;;;   :changed.
;;;;   THE SUCCESSOR SEARCH's null is the same search with the true
;;;;   continuation removed. It still finds a mutual strict nearest neighbour
;;;;   for 18 of the 5,586, 12 of them a new anchor, leading the next best by
;;;;   at most *SUCCESSOR-MARGIN-CEILING*. A gone anchor's successor must lead
;;;;   by more. At or under the ceiling the two distributions OVERLAP — 508 of
;;;;   the 5,586 title-stable sections lead their nearest other by no more —
;;;;   and the answer is :changed, for a person.
;;;;
;;;; THE VERDICTS. :continuous (tier 1, or tier 2's mutual nearest
;;;; neighbour). :successor (a gone anchor's mutual nearest neighbour is a NEW
;;;; anchor, leading by more than the ceiling). :changed (a retitled anchor
;;;; that is not its own mutual nearest neighbour; a successor in the overlap,
;;;; or one that the earlier revision had too; or no own text to compare).
;;;; :no-successor (a gone anchor with no mutual nearest neighbour). And
;;;; :ghost, which is not continuity: the anchor is not in FROM-REV, so the
;;;; citation is wrong at its own revision.
;;;;
;;;; Usage, the engine loaded:
;;;;   (load "tools/spec-continuity.lisp")
;;;;   (spec-continuity:continuity "xquery-40" "named-records-as-functions" "2026-10-13" nil)
;;;;   (spec-continuity:citation-continuity "spec:fn-40@2026-09-15#func-jposition")
;;;;   (spec-continuity:adoption-report "fn-40" "2026-10-13" nil)
;;;;   (spec-continuity:check :verbose t)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (tool '(("SPEC-QUERIES" . "tools/spec-queries.lisp")
                  ("SPEC-DRAFTS" . "tools/spec-drafts.lisp")))
    (unless (find-package (car tool))
      (load (merge-pathnames (cdr tool) (asdf:system-source-directory :cl-xml-vocabularies))))))

(defpackage #:spec-continuity
  (:use #:cl)
  (:export #:continuity #:compare #:citation-continuity #:controls
           #:adoption-report #:title-stable-advisory #:check #:*successor-margin-ceiling*))

(in-package #:spec-continuity)

(defparameter *successor-margin-ceiling* 0.1918d0
  "The largest lead over the next best that the successor search reaches
   with the true continuation REMOVED (CONTROLS :ceiling): a title-stable
   section's search, which must find nothing, finding a new anchor anyway.
   Measured, internal record of 2026-11-04 S1, over the 19 pairs of held revisions: XQuery 4.0's
   #id-record-test, 15 September to 13 October, finds
   #id-structural-record-types, where its definitions went, leading by
   0.19179. Not picked: CHECK re-measures it and reds when the held
   revisions say otherwise, so a newly held revision re-takes it from its
   controls.")

(defparameter *measure*
  "TF-IDF cosine of the sections' own text (IDF over TO's sections); continuity is mutual strict nearest neighbours"
  "What the :measure of every tier-2 answer names.")

;;; ------------------------------------------------------- reading a revision

(defun date-of (key rev)
  "REV as the register's date for document KEY: REV's own date (REV a date,
   or a retrieval SHA-256 prefix the register resolves), or the current
   revision's when REV is NIL."
  (getf (spec-drafts:find-revision key rev) :date))

(defun doc-key (key date)
  "KEY@DATE, the name spec-queries resolves through the register."
  (format nil "~A@~A" key date))

(defun records (answer)
  "A query's `id | text' lines as (ID . TEXT) pairs, in their order."
  (loop for line in (uiop:split-string answer :separator '(#\Newline))
        for at = (search " | " line)
        when at collect (cons (subseq line 0 at) (subseq line (+ at 3)))))

(defvar *titles* (make-hash-table :test 'equal)
  "(KEY . DATE) -> a hash of anchor -> title, memoised per image.")

(defvar *sections* (make-hash-table :test 'equal)
  "(KEY . DATE) -> (BLOCKS . ORDER), see SECTIONS; memoised per image.")

(defvar *vectors* (make-hash-table :test 'equal)
  "(KEY DATE IDF-DATE) -> a hash of anchor -> its own text as a vector
   (WEIGHTS . NORM), the IDF taken over IDF-DATE's sections; memoised.")

(defun titles (key date)
  "Every section's title at KEY@DATE, a hash of anchor -> title: tier 1's
   only reading (spec-queries :section-titles), no section text."
  (or (gethash (cons key date) *titles*)
      (setf (gethash (cons key date) *titles*)
            (let ((h (make-hash-table :test 'equal)))
              (loop for (id . title) in (records (spec-queries:query :section-titles (doc-key key date) :prefix ""))
                    unless (gethash id h) do (setf (gethash id h) title))
              h))))

(defun sections (key date)
  "KEY@DATE's sections as (values BLOCKS ORDER): BLOCKS a hash of anchor ->
   its own blocks in order (spec-queries :section-blocks); ORDER every
   anchor :section-titles lists, in document order, sections with no own
   text included."
  (let ((hit (or (gethash (cons key date) *sections*)
                 (setf (gethash (cons key date) *sections*)
                       (let ((h (make-hash-table :test 'equal)))
                         (loop for (id . text) in (records (spec-queries:query :section-blocks (doc-key key date) :prefix ""))
                               do (push text (gethash id h)))
                         (maphash (lambda (id blocks) (setf (gethash id h) (reverse blocks))) h)
                         (cons h (remove-duplicates
                                  (mapcar #'car (records (spec-queries:query :section-titles (doc-key key date) :prefix "")))
                                  :test #'string= :from-end t)))))))
    (values (car hit) (cdr hit))))

(defun section-order (key date)
  "Every anchor of KEY@DATE, in document order."
  (nth-value 1 (sections key date)))

(defun own-blocks (key date anchor)
  "ANCHOR's own blocks at KEY@DATE."
  (gethash anchor (sections key date)))

(defun subsections (key date anchor)
  "The sections directly inside ANCHOR at KEY@DATE, as \"id heading\"
   strings (spec-queries :subsections): what its own text leaves out."
  (when anchor
    (mapcar (lambda (r) (format nil "~A ~A" (car r) (cdr r)))
            (records (spec-queries:query :subsections (doc-key key date) :id anchor)))))

(defun words (text)
  "TEXT's words, lower case: maximal runs of letters, digits and the
   characters : - _ (so fn:parse-csv and record-type stay whole), trimmed of
   those three at either end, of two characters or more."
  (let ((out '()) (word (make-string-output-stream)))
    (flet ((flush ()
             (let ((w (string-trim ":-_" (get-output-stream-string word))))
               (when (>= (length w) 2) (push w out)))))
      (loop for c across (string-downcase text)
            do (if (or (alphanumericp c) (find c ":-_"))
                   (write-char c word)
                   (flush)))
      (flush))
    (nreverse out)))

(defun own-text (blocks)
  "BLOCKS as one text, a space between each."
  (format nil "~{~A~^ ~}" blocks))

(defun document-frequencies (key date)
  "(values DF N): DF a hash of word -> how many of KEY@DATE's sections have
   it in their own text; N the number of sections."
  (multiple-value-bind (blocks order) (sections key date)
    (let ((df (make-hash-table :test 'equal)))
      (dolist (id order)
        (dolist (w (remove-duplicates (words (own-text (gethash id blocks))) :test #'string=))
          (incf (gethash w df 0))))
      (values df (length order)))))

(defun weigh (words df n)
  "WORDS as a TF-IDF vector (WEIGHTS . NORM): each word's count times the
   smoothed IDF, 1 + ln((1 + N) / (1 + its DF))."
  (let ((w (make-hash-table :test 'equal)) (norm 0d0))
    (dolist (word words) (incf (gethash word w 0)))
    (maphash (lambda (word count)
               (let ((x (* count (+ 1d0 (log (/ (+ 1d0 n) (+ 1d0 (gethash word df 0))))))))
                 (setf (gethash word w) x)
                 (incf norm (* x x))))
             w)
    (cons w (sqrt norm))))

(defun vectors (key date idf-date)
  "KEY@DATE's sections as a hash of anchor -> own-text vector (WEIGH), the
   IDF over KEY@IDF-DATE's sections; a section with no own text has norm 0."
  (or (gethash (list key date idf-date) *vectors*)
      (setf (gethash (list key date idf-date) *vectors*)
            (multiple-value-bind (df n) (document-frequencies key idf-date)
              (multiple-value-bind (blocks order) (sections key date)
                (let ((h (make-hash-table :test 'equal)))
                  (dolist (id order h)
                    (setf (gethash id h) (weigh (words (own-text (gethash id blocks))) df n)))))))))

(defun cosine (a b)
  "The cosine of two vectors (WEIGH); 0 when either has no words."
  (if (or (zerop (cdr a)) (zerop (cdr b)))
      0d0
      (let ((dot 0d0))
        (maphash (lambda (word x)
                   (let ((y (gethash word (car b)))) (when y (incf dot (* x y)))))
                 (car a))
        (/ dot (cdr a) (cdr b)))))

(defun nearest (vector key date vectors &optional exclude)
  "The section of KEY@DATE (VECTORS its own-text vectors) nearest VECTOR,
   the anchor EXCLUDE left out, as (values ANCHOR SCORE SECOND STRICT-P):
   SECOND the next best score, STRICT-P whether ANCHOR leads it. Document
   order breaks a tie, and a tie is never strict."
  (let ((best nil) (b -1d0) (s -1d0))
    (dolist (id (section-order key date))
      (unless (equal id exclude)
        (let ((c (cosine vector (gethash id vectors))))
          (cond ((> c b) (setf s b b c best id))
                ((> c s) (setf s c))))))
    (values best (max b 0d0) (max s 0d0) (> b s))))

(defun strict-nearest (vector key date vectors &optional exclude)
  "NEAREST's anchor when it leads strictly, NIL on a tie."
  (multiple-value-bind (best score second strict) (nearest vector key date vectors exclude)
    (declare (ignore score second))
    (and strict best)))

(defun mutual-p (key from to a b &optional exclude)
  "Whether section A at FROM and section B at TO are each other's strict
   nearest neighbours by own text (IDF over TO), as (values MUTUAL-P
   FORWARD REVERSE): FORWARD TO's strict nearest to A (the anchor EXCLUDE
   left out), REVERSE FROM's strict nearest to B, each NIL on a tie."
  (let* ((fv (vectors key from to)) (tv (vectors key to to))
         (forward (strict-nearest (gethash a fv) key to tv exclude))
         (reverse (and (gethash b tv) (strict-nearest (gethash b tv) key from fv))))
    (values (and (equal forward b) (equal reverse a)) forward reverse)))

(defun word-delta (from-text to-text &optional (n 8))
  "The N words FROM-TEXT has most more of than TO-TEXT, and the N TO-TEXT
   has most more of, as (values LOST GAINED), each a list of (WORD . BY)."
  (let ((d (make-hash-table :test 'equal)))
    (dolist (w (words from-text)) (incf (gethash w d 0)))
    (dolist (w (words to-text)) (decf (gethash w d 0)))
    (let ((all (sort (loop for w being the hash-keys of d using (hash-value x)
                           unless (zerop x) collect (cons w x))
                     #'string< :key #'car)))
      (flet ((top (pairs) (subseq pairs 0 (min n (length pairs)))))
        (values (top (stable-sort (remove-if-not #'plusp all :key #'cdr) #'> :key #'cdr))
                (top (mapcar (lambda (x) (cons (car x) (- (cdr x))))
                             (stable-sort (remove-if-not #'minusp all :key #'cdr) #'< :key #'cdr))))))))

(defun changed-text (from-blocks to-blocks)
  "What changed between two sections' own text, as a plist: :blocks-removed
   and :blocks-added, how many blocks are in one verbatim and not the other;
   :removed and :added, the first two of each, cut at 200 characters; and
   :words-lost and :words-gained (WORD-DELTA)."
  (flet ((only (these those) (remove-if (lambda (b) (member b those :test #'string=)) these))
         (clip (b) (if (> (length b) 200) (concatenate 'string (subseq b 0 200) "…") b)))
    (let ((removed (only from-blocks to-blocks)) (added (only to-blocks from-blocks)))
      (multiple-value-bind (lost gained) (word-delta (own-text from-blocks) (own-text to-blocks))
        (list :blocks-removed (length removed) :blocks-added (length added)
              :removed (mapcar #'clip (subseq removed 0 (min 2 (length removed))))
              :added (mapcar #'clip (subseq added 0 (min 2 (length added))))
              :words-lost lost :words-gained gained)))))

(defun evidence (key anchor from to other)
  "The text half of a tier-2 answer: ANCHOR's subsections at FROM and
   OTHER's at TO, stated either way, and what changed from ANCHOR's own text
   at FROM to OTHER's at TO (OTHER the same anchor, or a candidate)."
  (list :subsections (list :from (subsections key from anchor) :to (subsections key to other))
        :changed-text (changed-text (own-blocks key from anchor) (and other (own-blocks key to other)))))

(defun examine-present (key anchor from to title-from title-to)
  "Tier 2 for an ANCHOR both revisions have: :continuous when its two
   sections are mutual strict nearest neighbours by own text; :changed
   otherwise (another section is nearer either way, a twin ties it, or a
   side has no own text to compare)."
  (let* ((a (gethash anchor (vectors key from to))) (b (gethash anchor (vectors key to to)))
         (self (cosine a b))
         (empty (or (zerop (cdr a)) (zerop (cdr b)))))
    (multiple-value-bind (other other-score) (nearest a key to (vectors key to to) anchor)
      (multiple-value-bind (mutual forward reverse) (mutual-p key from to anchor anchor)
        (list* :verdict (if (and mutual (not empty)) :continuous :changed) :tier 2
               :key key :anchor anchor :from from :to to :title-from title-from :title-to title-to
               :measure (list :name *measure* :self self :nearest-other other
                              :nearest-other-score other-score
                              :nearest-other-title (gethash other (titles key to))
                              :margin (- self other-score) :mutual (and mutual t)
                              :forward forward :reverse reverse)
               :reason (cond (empty "a side has no own text to compare (a section of subsections only): read it")
                             (mutual "each section's own text is the other's strict nearest neighbour")
                             (t (format nil "not mutual nearest neighbours: ~:[a tie~;~:*~A~] is nearest at ~A, ~:[a tie~;~:*~A~] at ~A"
                                        forward to reverse from)))
               (evidence key anchor from to anchor))))))

(defun gone-verdict (mutual new margin)
  "A gone anchor's verdict from its nearest section at TO: :successor for a
   mutual strict nearest neighbour that is a NEW anchor, leading by more
   than *SUCCESSOR-MARGIN-CEILING*; :changed for a mutual one short of that
   (the overlap) or one the earlier revision had too (text merged into a
   section that continues); :no-successor otherwise."
  (cond ((not mutual) :no-successor)
        ((and new (> margin *successor-margin-ceiling*)) :successor)
        (t :changed)))

(defun examine-gone (key anchor from to title-from)
  "Tier 2 for an ANCHOR that TO lacks: TO's sections searched for its
   successor by own text, judged by GONE-VERDICT."
  (let ((a (gethash anchor (vectors key from to))))
    (multiple-value-bind (best score second) (nearest a key to (vectors key to to))
      (let* ((mutual (and best (plusp (cdr a)) (mutual-p key from to anchor best)))
             (new (and best (null (gethash best (titles key from)))))
             (verdict (gone-verdict mutual new (- score second))))
        (list* :verdict verdict :tier 2 :key key :anchor anchor :from from :to to
               :title-from title-from :title-to nil
               :measure (list :name *measure* :nearest best :nearest-score score
                              :nearest-title (gethash best (titles key to))
                              :second-score second :margin (- score second)
                              :ceiling *successor-margin-ceiling* :mutual (and mutual t) :new new)
               :successor (when (member verdict '(:successor :changed))
                            (list :anchor best :title (gethash best (titles key to)) :new new))
               :reason (ecase verdict
                         (:successor "its nearest section at TO is a new anchor, each the other's strict nearest neighbour, leading by more than the ceiling")
                         (:changed (if new
                                       "a mutual nearest neighbour, but its lead is within the ceiling, where unrelated searches reach too: read it"
                                       "its mutual nearest neighbour is a section the earlier revision has too: its text went into one that continues; read it"))
                         (:no-successor "no section at TO is its mutual strict nearest neighbour"))
               (evidence key anchor from to best))))))

(defun same-title-p (title-from title-to)
  "Tier 1's test: the two titles are the same, verbatim."
  (and title-from title-to (string= title-from title-to)))

(defun continuity (key anchor from-rev to-rev &key text)
  "Does ANCHOR of document KEY (\"fn-40\", :fn-40), as revision FROM-REV has
   it, still refer to the same section at TO-REV? Each REV is a date or a
   retrieval SHA-256 prefix the register holds, NIL for the current one. A
   plist: :verdict (:continuous :successor :changed :no-successor; or :ghost
   when FROM-REV has no such anchor, :not-a-section when it marks an element
   inside a section), :tier, :key :anchor :from :to,
   :title-from :title-to, and for tier 2 :measure, :successor,
   :subsections, :changed-text and :reason. See the file header. TEXT true
   examines a title-stable anchor by its text too (tier 2), which tier 1
   would settle unread."
  (let* ((key (string-downcase (string key)))
         (from (date-of key from-rev)) (to (date-of key to-rev))
         (title-from (gethash anchor (titles key from)))
         (title-to (gethash anchor (titles key to))))
    (cond ((and (null title-from)
                (plusp (length (spec-queries:query :anchor (doc-key key from) :id anchor))))
           (list :verdict :not-a-section :key key :anchor anchor :from from :to to
                 :reason (format nil "~A marks an element inside a section of ~A@~A, not a section: continuity reads sections, and citation-targets judges this one" anchor key from)))
          ((null title-from)
           (list :verdict :ghost :key key :anchor anchor :from from :to to
                 :reason (format nil "~A is no section of ~A@~A: the citation is wrong at its own revision" anchor key from)))
          ((and (not text) (same-title-p title-from title-to))
           (list :verdict :continuous :tier 1 :key key :anchor anchor :from from :to to
                 :title-from title-from :title-to title-to
                 :reason "the same anchor with the same verbatim title; no section text read"))
          (title-to (examine-present key anchor from to title-from title-to))
          (t (examine-gone key anchor from to title-from)))))

(defun compare (key anchor-a from-rev anchor-b to-rev)
  "Tier 2's rule applied to ANY two sections: is ANCHOR-B at TO-REV the
   continuation of ANCHOR-A at FROM-REV, the two being each other's strict
   nearest neighbours by own text? A plist: :verdict (:continuous or
   :changed), :score, and :forward and :reverse, the strict nearest each
   way (NIL on a tie). The unrelated-pair control: two different sections
   must read :changed."
  (let* ((key (string-downcase (string key)))
         (from (date-of key from-rev)) (to (date-of key to-rev))
         (a (gethash anchor-a (vectors key from to))) (b (gethash anchor-b (vectors key to to))))
    (multiple-value-bind (mutual forward reverse) (mutual-p key from to anchor-a anchor-b)
      (list :verdict (if mutual :continuous :changed) :key key :from from :to to
            :anchor anchor-a :other anchor-b :score (and a b (cosine a b))
            :forward forward :reverse reverse))))

(defun citation-continuity (citation &key from-rev to-rev text)
  "CITATION — spec:KEY#ANCHOR or spec:KEY@REV#ANCHOR, any title after it
   ignored — through CONTINUITY, against TO-REV (NIL, the current one). An
   @REV citation is read from its REV. A plain one was written against the
   revision current at the time, which only the caller knows: FROM-REV,
   required for it."
  (let* ((s (string-trim " " citation))
         (body (if (eql 0 (search "spec:" s)) (subseq s 5) s))
         (hash (or (position #\# body) (error "spec-continuity: ~S is not an anchor citation" citation)))
         (end (or (position-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\LEFT_DOUBLE_QUOTATION_MARK))) body :start hash)
                  (length body))))
    (multiple-value-bind (key rev) (spec-drafts:split-key (subseq body 0 hash))
      (unless (or rev from-rev)
        (error "spec-continuity: ~S names no revision; a plain citation needs FROM-REV, the revision current when it was written" citation))
      (continuity key (subseq body (1+ hash) end) (or rev from-rev) to-rev :text text))))

(defun held-dates (key)
  "The dates of every revision of KEY the register holds, earliest first."
  (sort (loop for r in (spec-drafts:revisions)
              when (string= (getf r :key) key) collect (getf r :date))
        #'string<))

(defun held-keys ()
  "Every document key the register holds more than one revision of, and
   that spec-queries reads (SPEC-DRAFTS::TRACKED-FILE-OF): continuity reads
   a revision's sections through spec-queries. Since internal record of 2026-11-05 S5 the
   register holds two revisions of xforms-20, a wiki page with no section
   elements, which spec-queries does not track: it is left out, and its
   citations are file paths (specs/xforms-20.xml#ID), not anchor citations."
  (let ((keys (remove-duplicates (mapcar (lambda (r) (getf r :key)) (spec-drafts:revisions))
                                 :test #'string= :from-end t)))
    (remove-if-not (lambda (k) (and (rest (held-dates k)) (spec-drafts::tracked-file-of k))) keys)))

(defun stable-p (key from to anchor)
  "Whether ANCHOR is title-stable from FROM to TO (tier 1 would settle it)
   with own text on both sides: a control tier 2 must read continuous."
  (let ((a (gethash anchor (vectors key from to))) (b (gethash anchor (vectors key to to))))
    (and b (same-title-p (gethash anchor (titles key from)) (gethash anchor (titles key to)))
         (plusp (cdr a)) (plusp (cdr b)))))

(defun pair-controls (key from to)
  "The controls of one pair of held revisions, a plist (CONTROLS sums them):
   :stable, :stable-continuous, :stable-misses ((KEY FROM TO ANCHOR NEAREST)
   each), :unrelated-old, :unrelated-new, :blinded ((KEY FROM TO ANCHOR
   FOUND LEAD NEW-P) each) and :leads (each stable section's lead over its
   nearest other)."
  (let ((stable 0) (continuous 0) (unrelated-old 0) misses unrelated-new blinded leads
        (tv (vectors key to to)) (ft (titles key from)))
    (dolist (a (section-order key from))
      (when (stable-p key from to a)
        (incf stable)
        (multiple-value-bind (mutual forward) (mutual-p key from to a a)
          (if mutual (incf continuous) (push (list key from to a forward) misses))
          ;; an OTHER section as A's continuation: unrelated, unless new
          (when (and forward (not (equal forward a)) (mutual-p key from to a forward))
            (if (gethash forward ft) (incf unrelated-old) (push (list key from to a forward) unrelated-new))))
        ;; the successor search with A's own continuation removed
        (let ((va (gethash a (vectors key from to))))
          (multiple-value-bind (found score second strict) (nearest va key to tv a)
            (push (- (cosine va (gethash a tv)) score) leads)
            (when (and strict (mutual-p key from to a found a))
              (push (list key from to a found (- score second) (null (gethash found ft))) blinded))))))
    (list :stable stable :stable-continuous continuous :stable-misses (nreverse misses)
          :unrelated-old unrelated-old :unrelated-new (nreverse unrelated-new)
          :blinded (nreverse blinded) :leads leads)))

(defun controls (&key (keys (held-keys)))
  "The known-good and known-bad cells the threshold is taken from, over
   every pair of held revisions (earlier, later) of KEYS. A plist:
   :pairs; :stable, the title-stable sections with own text on both sides,
   which must read continuous, and :stable-continuous, those that do;
   :stable-misses, the rest; :unrelated-old, an existing other section read
   as one's continuation, which must be 0; :unrelated-new, a NEW section so
   read (its text went there); :blinded, the successor search finding
   something with the true continuation removed; :ceiling, the largest lead
   of a :blinded find that is a new anchor (*SUCCESSOR-MARGIN-CEILING*
   records it); and :overlap, the stable sections whose lead over their
   nearest other is at or under that ceiling (renamed, they would read
   :changed)."
  (let ((all (loop for key in keys
                   append (loop for (from . later) on (held-dates key)
                                append (loop for to in later collect (pair-controls key from to))))))
    (flet ((sum (k) (reduce #'+ all :key (lambda (p) (getf p k))))
           (join (k) (loop for p in all append (getf p k))))
      (let* ((blinded (join :blinded))
             (ceiling (reduce #'max (remove-if-not #'seventh blinded) :key #'sixth :initial-value 0d0)))
        (list :pairs (length all) :stable (sum :stable) :stable-continuous (sum :stable-continuous)
              :stable-misses (join :stable-misses) :unrelated-old (sum :unrelated-old)
              :unrelated-new (join :unrelated-new) :blinded blinded :ceiling ceiling
              :overlap (count-if (lambda (lead) (<= lead ceiling)) (join :leads)))))))

(defun anchor-citations (key)
  "Every anchor citation of document KEY in src/, tools/, test/ and the
   living documents, as (FILE LINE ANCHOR REV) — REV NIL for a plain one:
   the :spec-fragment edges of citation-targets' ANCHOR-GUARD-EDGES, which
   is loaded on first use, with spec-cohesion."
  (unless (find-package "CITATION-TARGETS")
    (asdf:load-system "cl-xml-vocabularies/spec-cohesion")
    (load (merge-pathnames "tools/citation-target-check.lisp" (asdf:system-source-directory :cl-xml-vocabularies))))
  (flet ((sc (name) (symbol-function (find-symbol name "CL-XML-VOCABULARIES/SPEC-COHESION"))))
    (loop with want = (intern (string-upcase key) :keyword)
          for e in (funcall (find-symbol "ANCHOR-GUARD-EDGES" "CITATION-TARGETS"))
          when (and (eq (funcall (sc "EDGE-KIND") e) :spec-fragment)
                    (eq (funcall (sc "EDGE-SPEC-KEY") e) want))
            collect (list (funcall (sc "EDGE-FILE") e) (funcall (sc "EDGE-LINE") e)
                          (string-left-trim "#" (funcall (sc "EDGE-SPEC-ID") e))
                          (funcall (sc "EDGE-REVISION") e)))))

(defun title-stable-advisory (key from-rev to-rev)
  "TIER 1'S BLIND SPOT, read (David, 2026-11-05, internal record of 2026-11-04 Q5: an advisory
   list): every anchor of KEY that tier 1 settles unread from FROM-REV to
   TO-REV — the same anchor, the same verbatim title, own text on both sides
   (STABLE-P) — whose two sections are NOT mutual strict nearest neighbours
   by own text. As (values ADVISORY TIES STABLE): ADVISORY a list, in
   document order, of plists :anchor :title :forward (TO's section strictly
   nearest the earlier text, another anchor: where the text went) and
   :reverse; TIES how many such anchors were left out because a twin ties
   (no strict nearest either way: word-for-word twins, internal record of 2026-11-04 S1's 42);
   STABLE how many title-stable anchors were read. It judges nothing:
   CONTINUITY's verdicts are not consulted or changed, and a person reads
   the list. Measured, internal record of 2026-11-04 S1: XSLT's #shallow-copy and XPath's and
   XQuery's #id-record-test are the known cases from 15 September. A key
   spec-queries does not read (xforms-20, a wiki page) has no sections to
   compare: (values NIL 0 0)."
  (unless (spec-drafts::tracked-file-of (string-downcase (string key)))
    (return-from title-stable-advisory (values nil 0 0)))
  (let* ((key (string-downcase (string key)))
         (from (date-of key from-rev)) (to (date-of key to-rev))
         (advisory '()) (ties 0) (stable 0))
    (dolist (a (section-order key from))
      (when (stable-p key from to a)
        (incf stable)
        (multiple-value-bind (mutual forward reverse) (mutual-p key from to a a)
          (unless mutual
            (if (or (and forward (not (equal forward a))) (and reverse (not (equal reverse a))))
                (push (list :anchor a :title (gethash a (titles key from))
                            :forward forward :forward-title (and forward (gethash forward (titles key to)))
                            :reverse reverse)
                      advisory)
                (incf ties))))))
    (values (nreverse advisory) ties stable)))

(defun adoption-report (key from-rev to-rev &key (stream *standard-output*) (citations (anchor-citations key))
                                                (advisory t))
  "THE STEP AFTER A NEW DRAFT ARRIVES (tools/spec-drafts.lisp, ADOPTING A
   NEWER DRAFT): every anchor citation of KEY (ANCHOR-CITATIONS) through
   CONTINUITY against TO-REV, a plain one read from FROM-REV (the revision
   current until the adoption) and a spec:KEY@REV one from its REV. Prints
   the count tier 1 settles FIRST, then every anchor tier 2 examined, with
   its verdict and the lines citing it. Then, APART FROM THE VERDICTS and
   changing none of them, with ADVISORY (the default; David, 2026-11-05,
   internal record of 2026-11-04 Q5), tier 2 over every title-stable anchor from FROM-REV to
   TO-REV (TITLE-STABLE-ADVISORY): the anchors tier 1 settled unread whose
   text is nearer another section, each with where it went and how many
   citations name it. Returns a plist: :citations, :tier-1 (citations
   settled unread), :verdicts ((VERDICT . CITATIONS) …), :examined, each
   tier-2 or ghost answer with its citations as :sites, and :advisory (each
   TITLE-STABLE-ADVISORY entry with its citing lines as :sites)."
  (let ((answers (make-hash-table :test 'equal)) (tier-1 0) (verdicts '()) (examined '()))
    (dolist (c citations)
      (destructuring-bind (file line anchor rev) c
        (let* ((from (or rev from-rev))
               (r (or (gethash (cons anchor from) answers)
                      (setf (gethash (cons anchor from) answers)
                            (handler-case (continuity key anchor from to-rev)
                              (error (c) (list :verdict :unknown-revision :key key :anchor anchor :from from
                                               :reason (princ-to-string c))))))))
          (if (eql (getf r :tier) 1) (incf tier-1) (setf (getf r :sites) (append (getf r :sites) (list (format nil "~A:~D" file line)))))
          (setf (gethash (cons anchor from) answers) r)
          (incf (getf verdicts (getf r :verdict) 0)))))
    (maphash (lambda (k r) (declare (ignore k)) (unless (eql (getf r :tier) 1) (push r examined))) answers)
    (format stream "~&spec-continuity ~A ~A -> ~A: tier 1 settles ~D of ~D anchor citations unread~%"
            key (date-of key from-rev) (date-of key to-rev) tier-1 (length citations))
    (dolist (r (sort examined #'string< :key (lambda (r) (getf r :anchor))))
      (format stream "~&  ~(~A~)  ~A@~A~@[ -> ~A~]  ~@[~S~] ~@[-> ~S~]  ~D site~:P~%"
              (getf r :verdict) (getf r :anchor) (getf r :from) (getf (getf r :successor) :anchor)
              (getf r :title-from) (getf r :title-to) (length (getf r :sites))))
    (let ((listed
            (when advisory
              (multiple-value-bind (entries ties stable) (title-stable-advisory key from-rev to-rev)
                (let ((from (date-of key from-rev)))
                  (format stream "~&  ADVISORY, not a verdict (tier 2 over ~D title-stable anchor~:P; no verdict above changed): ~D whose text is nearer another section, ~D twin tie~:P not listed~%"
                          stable (length entries) ties)
                  (mapcar (lambda (e)
                            (let ((sites (loop for (file line anchor rev) in citations
                                               when (and (string= anchor (getf e :anchor)) (equal (or rev from) from))
                                                 collect (format nil "~A:~D" file line))))
                              (format stream "~&    advisory  ~A ~S~@[ -> nearest ~A~]~@[ ~S~]  ~D cited site~:P~%"
                                      (getf e :anchor) (getf e :title) (getf e :forward) (getf e :forward-title) (length sites))
                              (append e (list :sites sites))))
                          entries))))))
      (list :citations (length citations) :tier-1 tier-1
            :verdicts (loop for (v n) on verdicts by #'cddr collect (cons v n)) :examined examined
            :advisory listed))))

(defparameter *pins*
  '(("tier 1: a title-stable anchor is settled unread"
     (continuity "fn-40" "func-array-empty" "2026-09-15" nil)
     ((:verdict) :continuous) ((:tier) 1) ((:measure) nil))
    ("tier 2 on the same anchor by its text"
     (continuity "fn-40" "func-array-empty" "2026-09-15" nil :text t)
     ((:verdict) :continuous) ((:tier) 2) ((:measure :mutual) t))
    ("a retitled anchor whose text continues (Nominative -> Labeled)"
     (continuity "xquery-40" "named-records-as-functions" "2026-10-13" nil)
     ((:verdict) :continuous) ((:tier) 2)
     ((:title-from) "Constructor Functions for Nominative Record Types")
     ((:title-to) "Constructor Functions for Labeled Record Types") ((:measure :self) :present))
    ("a gone anchor with a successor, a new anchor leading past the ceiling"
     (continuity "xpath-40" "id-item-subtype-structural-records" "2026-10-13" nil)
     ((:verdict) :successor) ((:successor :anchor) "id-item-subtype-simple-records")
     ((:successor :title) "Subtyping Simple Record Types") ((:changed-text :words-lost) :present))
    ("a gone anchor whose successor leads within the ceiling: the overlap, for a person"
     (continuity "xpath-40" "id-structural-record-types" "2026-10-13" nil)
     ((:verdict) :changed) ((:successor :anchor) "id-simple-record-types") ((:measure :mutual) t))
    ("a removed function has no successor"
     (continuity "fn-40" "func-jposition" "2026-09-15" nil)
     ((:verdict) :no-successor) ((:successor) nil) ((:measure :nearest) "func-jkey"))
    ("KNOWN MOVED: #shallow-copy's rules went to #id-shallow-copy-xnode"
     (continuity "xslt-40" "shallow-copy" "2026-09-15" nil :text t)
     ((:verdict) :changed) ((:measure :forward) "id-shallow-copy-xnode"))
    ("KNOWN MOVED: #id-record-test's definitions went to #id-simple-record-types"
     (continuity "xpath-40" "id-record-test" "2026-09-15" nil :text t)
     ((:verdict) :changed) ((:measure :forward) "id-simple-record-types"))
    ("tier 1's blind spot, pinned: it settles the known-moved #shallow-copy unread"
     (continuity "xslt-40" "shallow-copy" "2026-09-15" nil)
     ((:verdict) :continuous) ((:tier) 1))
    ("UNRELATED: fn:lower-case is not fn:upper-case's continuation"
     (compare "fn-40" "func-upper-case" "2026-09-15" "func-lower-case" nil)
     ((:verdict) :changed))
    ("UNRELATED TWINS: XHTML's item-separator, word for word XML's, is not its continuation"
     (compare "ser-40" "XML_ITEM-SEPARATOR" "2026-09-15" "XHTML_ITEM-SEPARATOR" nil)
     ((:verdict) :changed) ((:score) 1.0d0))
    ("an anchor its own revision lacks is a ghost, not a verdict on continuity"
     (continuity "fn-40" "no-such-anchor" "2026-09-15" nil)
     ((:verdict) :ghost))
    ("an anchor inside a section (an error code's) is not a section, nor a ghost"
     (continuity "xslt-40" "err-XTSE0020" "2026-09-15" nil)
     ((:verdict) :not-a-section))
    ("an @REV citation goes through, read from its REV"
     (citation-continuity "spec:xquery-40@2026-10-13#named-records-as-functions “Constructor Functions for Nominative Record Types”")
     ;; :to is the current revision: 2026-10-28 until internal record of 2026-11-15 S2 adopted
     ;; the drafts of 11 November 2026
     ((:verdict) :continuous) ((:from) "2026-10-13") ((:to) "2026-11-11"))
    ("a plain citation goes through, read from the FROM-REV given"
     (citation-continuity "spec:fn-40#func-array-empty" :from-rev "2026-10-13")
     ((:verdict) :continuous) ((:tier) 1) ((:from) "2026-10-13"))
    ;; internal record of 2026-12-08 (decision of 2026-12-08): a 1.2 draft, whose headings sit in
    ;; ReSpec's div.header-wrapper. The register holds one revision of each
    ;; (internal record of 2026-12-08), so its dated draft and its current revision are one:
    ;; tier 1 by its title, and tier 2 by its own text, the wrapper left out
    ("a 1.2 draft's dated revision reads its own sections (tier 1)"
     (citation-continuity "spec:rdf12-turtle@2026-11-11#reifying-triples")
     ((:verdict) :continuous) ((:tier) 1) ((:title-from) "Reifying Triples"))
    ("a 1.2 draft's section by its own text (tier 2)"
     (continuity "sparql12-query" "func-langdir" "2026-12-01" nil :text t)
     ((:verdict) :continuous) ((:tier) 2) ((:measure :mutual) t)))
  "CHECK's pins, (LABEL (FUNCTION . ARGUMENTS) (PATH VALUE) …): PATH a list
   of indicators into the answer's plists, VALUE what must be there (EQUAL),
   or :PRESENT for anything but NIL. Each was measured cold before it was
   pinned (internal record of 2026-11-04 S1).")

(defun pin-failures (answer expectations)
  "Each of a pin's EXPECTATIONS, (PATH VALUE), that ANSWER does not meet, as
   a sentence."
  (loop for (path value) in expectations
        for got = (reduce (lambda (plist k) (and (listp plist) (getf plist k))) path :initial-value answer)
        unless (if (eq value :present) got (equal got value))
          collect (format nil "~{~(~S~)~^ ~} is ~S, not ~S" path got value)))

(defun call-with-own-caches (function)
  "Call FUNCTION with this file's tables and spec-queries' parsed documents
   bound to tables of its own, so what it reads dies when it returns. CHECK
   parses every held revision of seven drafts: measured in a cold image, the
   tables kept 190 MB and the documents 531 MB after the suite, and the full
   gate's run shares that image, whose heap the XSLT 4.0 suite then exhausted.
   The documents already parsed stay visible and stay parsed."
  (let ((documents (make-hash-table :test 'equal)))
    (maphash (lambda (key value) (setf (gethash key documents) value))
             spec-queries::*documents*)
    (let ((*titles* (make-hash-table :test 'equal))
          (*sections* (make-hash-table :test 'equal))
          (*vectors* (make-hash-table :test 'equal))
          (spec-queries::*documents* documents))
      (funcall function))))

(defun check-in-own-caches (&key verbose (stream *standard-output*))
  "The pins (*PINS*) and the controls (CONTROLS, re-measured), as (values
   PASS FAIL SKIP). The controls' rows: no section both revisions have reads
   as another's continuation; the recorded *SUCCESSOR-MARGIN-CEILING* is the
   measured one; and the two known-moved sections read :changed by their
   text. Then the advisory list's rows (TITLE-STABLE-ADVISORY, internal record of 2026-11-05
   S6): from 15 September, XSLT's #shallow-copy and XPath's and XQuery's
   #id-record-test are listed with the anchor their text went to, and each
   still reads :continuous at tier 1. Skips, saying so, when the engine is
   not loaded; a row whose revision's copy, or the register, is absent
   (SPEC-COPIES, internal record of 2026-12-01) is a skip naming it."
  (unless (spec-queries::engine-available-p)
    (format stream "~&  [spec-continuity: engine not loaded — skipped]~%")
    (return-from check-in-own-caches (values 0 0 1)))
  (let ((pass 0) (fail 0) (skip 0))
    (labels ((note (ok fmt &rest args)
               (if ok (incf pass) (incf fail))
               (when (or verbose (not ok))
                 (format stream "~&  ~:[FAIL~;pass~]  spec-continuity ~?~%" ok fmt args)))
             (rows (cells name thunk)
               ;; CELLS rows that read held revisions: when a reader in
               ;; THUNK reaches an absent copy, the rows not yet noted are
               ;; skips naming it
               (let ((before (+ pass fail skip)))
                 (spec-copies:call-skipping-absent
                  thunk
                  (lambda (copy)
                    (let ((left (max 1 (- cells (- (+ pass fail skip) before)))))
                      (incf skip left)
                      (format stream "~&  skip  spec-continuity ~A — ~A (~D row~:P)~%"
                              name (spec-copies:absent-reason copy) left)))))))
      (dolist (pin *pins*)
        (destructuring-bind (label call &rest expectations) pin
          (rows 1 label
                (lambda ()
                  (let ((wrong (pin-failures (handler-case (apply (car call) (cdr call))
                                               (error (c) (list :error (princ-to-string c))))
                                             expectations)))
                    (note (null wrong) "~A — ~:[~{~A~^; ~}~;as pinned~]" label (null wrong) wrong))))))
      (rows 3 "controls"
            (lambda ()
              (let* ((c (controls))
                     (misses (mapcar #'fourth (getf c :stable-misses))))
                (note (zerop (getf c :unrelated-old))
                      "controls: a section both revisions have never reads as another's continuation (~D)"
                      (getf c :unrelated-old))
                (note (< (abs (- (getf c :ceiling) *successor-margin-ceiling*)) 5d-5)
                      "controls: the successor ceiling is the measured one — measured ~,4F, recorded ~,4F"
                      (getf c :ceiling) *successor-margin-ceiling*)
                (note (and (member "shallow-copy" misses :test #'string=) (member "id-record-test" misses :test #'string=))
                      "controls: the known-moved sections read :changed by their text (~D of ~D title-stable sections do not read continuous)"
                      (length misses) (getf c :stable))
                (when verbose
                  (format stream "~&  spec-continuity controls: ~D pairs, ~D title-stable, ~D continuous, ~D blinded finds, ceiling ~,4F, overlap ~D~%"
                          (getf c :pairs) (getf c :stable) (getf c :stable-continuous)
                          (length (getf c :blinded)) (getf c :ceiling) (getf c :overlap))))))
      ;; the advisory list (internal record of 2026-11-05 S6) finds the known-moved sections
      ;; that tier 1 settles unread, and changes no verdict of theirs
      (loop for (key anchor moved-to) in '(("xslt-40" "shallow-copy" "id-shallow-copy-xnode")
                                           ("xpath-40" "id-record-test" "id-simple-record-types")
                                           ("xquery-40" "id-record-test" "id-simple-record-types"))
            do (rows 1 (format nil "advisory: ~A #~A" key anchor)
                     (lambda ()
                       (let* ((entry (find anchor (title-stable-advisory key "2026-09-15" nil)
                                           :key (lambda (e) (getf e :anchor)) :test #'string=))
                              (verdict (continuity key anchor "2026-09-15" nil)))
                         (note (and entry (equal (getf entry :forward) moved-to)
                                    (eq (getf verdict :verdict) :continuous) (eql (getf verdict :tier) 1))
                               "advisory: ~A #~A from 15 September is listed, its text nearest #~A (~:[NOT LISTED~;~:*listed: ~A~]); its verdict stays ~(~S~), tier ~D"
                               key anchor moved-to (and entry (getf entry :forward))
                               (getf verdict :verdict) (getf verdict :tier)))))))
    (values pass fail skip)))

(defun check (&key verbose (stream *standard-output*))
  "CHECK-IN-OWN-CACHES, as (values PASS FAIL SKIP), with nothing it parsed
   left in the image afterwards (CALL-WITH-OWN-CACHES)."
  (call-with-own-caches
   (lambda () (check-in-own-caches :verbose verbose :stream stream))))
