;;;; lazy.lisp — the LAZY ASSEMBLY: XInclude as memory management, a policy
;;;; over the core (internal record of 2026-11-26; decisions of 2026-11-25, 2026-11-25, 2026-11-25 and 2026-11-25; internal record of 2026-11-25's
;;;; prototype, its F1-F9, made an engine API).
;;;;
;;;; An assembly is a SKELETON — the source copied by PROCESS-DOCUMENT under
;;;; a processor whose INCLUDE-WANTED-P answers NIL, so every xi:include
;;;; stays in it as it stands, xi:fallback and all (internal record of 2026-11-25 R1) — and one
;;;; PART per skeleton include, built on first REACH by PROCESS-INCLUDE on
;;;; that one include into a piece document of its own, under a processor
;;;; that retains nothing: exactly the top-level included items eager
;;;; resolution splices there, fixups and all (XInclude 1.0 §4.5.5,
;;;; XInclude 1.0 §4.5.6). Eviction is above the core.
;;;;
;;;; ── What a query sees (decision of 2026-11-25)
;;;;
;;;; A part is MOUNTED at its include (DOM:MOUNT-PIECE-DOCUMENT): its
;;;; top-level nodes answer the include's parent as theirs, so fn:root and
;;;; the ancestor axes reach the skeleton, and document order places them
;;;; where the include stands — after what precedes it, before what follows
;;;; it, in include order among parts — as in the merged document. The
;;;; skeleton's own child axis still sees the xi:include: a part is reached
;;;; through this API (REACH, WITH-PART), never by a query's descent, and
;;;; across parts through ASSEMBLY-ID and ASSEMBLY-XPOINTER.
;;;;
;;;; ── What is held, and what is charged (decisions of 2026-11-25, 2026-11-25)
;;;;
;;;; A part's CHARGE is DOM:PIECE-DOCUMENT-BYTES's bound, computed from its
;;;; records when it is built: what its columns hold plus the most that
;;;; navigating it can add (internal record of 2026-11-26 S1: a queried document's growth is its
;;;; wrappers and cached strings, one of each a record at most). The
;;;; assembly's RESIDENT sum is the charges of the parts resident now; when a
;;;; part would carry it past the BUDGET, or would not fit the evaluation's
;;;; ledger under its ceiling, parts are EVICTED until it fits — the least
;;;; recently reached first (one clock tick a reach, so no two tie), never
;;;; a PINNED part, never the part being reached. Sums alone decide: the
;;;; heap is never read. Each life of a part is charged to the evaluation's
;;;; ledger (DOM:METER-ASK) when it is brought in, and once to each further
;;;; evaluation that reaches it resident; its eviction is the declared
;;;; release point that credits the ledger charged (DOM:METER-RELEASE). An
;;;; evicted part is kept by a weak pointer: a reach while anything still
;;;; holds it REVIVES that copy, so a held node's identity never changes
;;;; (`is', generate-id, update targets) — and the revival is charged
;;;; exactly as a rebuild, so the collector decides which copy comes back
;;;; and never what the ledger says.
;;;;
;;;; ── Pins
;;;;
;;;; No reach happens inside a query on this API, so no eviction happens
;;;; while a query holds a variable, a sequence in flight, a map or a result
;;;; under construction. What the engine cannot see is what the host holds
;;;; between reaches; it says so by WITH-PART, which PINS the part for its
;;;; extent. A node the host keeps outside every pin is kept by its copy's
;;;; weak revival, outside the budget.
;;;;
;;;; ── Edits and volatile parts
;;;;
;;;; A part an XQUF update edited (DOM:PIECE-DOCUMENT-EDITS) is written to
;;;; the assembly's spill directory before its eviction and read from there
;;;; at its next build; so is a part no file backs (a URI-scheme
;;;; handler's), so a generator is called once. Its next life, revived or
;;;; read back, is charged the bound of the life written out. The include's
;;;; source is never written: the result is a copy (XInclude 1.0 §4.5).

(in-package #:cl-xml-vocabularies/xinclude)

(defclass skeleton-processor (xinclude-processor) ()
  (:documentation "WHEN: never, while the skeleton is copied — every
   xi:include stays in it as it stands, xi:fallback and all (internal record of 2026-11-25
   R1), for its part to be built when it is reached."))

(defmethod include-wanted-p ((processor skeleton-processor) include)
  (declare (ignore include))
  nil)

(defclass part-processor (xinclude-processor) ()
  (:documentation "The specification's processor for ONE part, retaining
   nothing: the acquired document is garbage once the part is copied
   (internal record of 2026-11-25 F1), so the part's document is its only life in memory."))

(defmethod retain-document ((processor part-processor) location loader)
  (declare (ignore location))
  (funcall loader))

(defclass lazy-part ()
  ((index :initarg :index :reader part-index)
   (include :initarg :include :reader part-include
            :documentation "The skeleton's xi:include: where the part is
   built from, and where it is mounted.")
   (volatile :initarg :volatile :reader part-volatile-p
             :documentation "True when no file backs it (REMOTE-HREF-P): it
   is written out before its first eviction, so its source is asked once.")
   (document :initform nil :accessor part-document
             :documentation "Its document while resident, else NIL.")
   (weak :initform nil :accessor part-weak
         :documentation "A weak pointer to its last document once evicted:
   a reach revives that copy while anything still holds it.")
   (charge :initform 0 :accessor part-charge
           :documentation "DOM:PIECE-DOCUMENT-BYTES's bound for its last
   build: what each life is charged.")
   (charged :initform nil :accessor part-charged
            :documentation "The ledger (DOM:LEDGER-METER) its present life
   is charged to, or NIL: its eviction credits that one.")
   (tick :initform 0 :accessor part-tick
         :documentation "The assembly's clock at its last reach.")
   (pins :initform 0 :accessor part-pins
         :documentation "The WITH-PART extents holding it now: while
   positive it is never evicted.")
   (spill :initform nil :accessor part-spill
          :documentation "The file its next life is read from, once an
   edited or volatile life of it was written out."))
  (:documentation "One xi:include of a LAZY-ASSEMBLY and the life it has."))

(defclass lazy-assembly ()
  ((skeleton :initarg :skeleton :reader assembly-skeleton
             :documentation "The skeleton's document: the source with every
   xi:include in it as it stands.")
   (base :initarg :base :reader assembly-base
         :documentation "The base URI the includes resolve against.")
   (parts :initarg :parts :reader assembly-parts
          :documentation "A LAZY-PART per skeleton include, in document order.")
   (budget :initarg :budget :reader assembly-budget
           :documentation "The resident sum, in charged bytes, past which
   parts are evicted.")
   (spill-directory :initarg :spill-directory :reader assembly-spill-directory)
   (resident :initform 0 :accessor assembly-resident
             :documentation "The charges of the parts resident now.")
   (peak :initform 0 :accessor assembly-peak
         :documentation "The highest RESIDENT has been.")
   (clock :initform 0 :accessor assembly-clock)
   (id-index :initform nil :accessor assembly-id-index)
   (log :initarg :log :initform nil :accessor assembly-log
        :documentation "When the assembly was made with :LOG T, its events
   newest first — (:BUILD|:REVIVE|:EVICT index charge) — else NIL.")
   (logging :initarg :logging :initform nil :reader assembly-logging-p)
   (counts :initform (list :builds 0 :revivals 0 :evictions 0 :spills 0)
           :accessor assembly-counts))
  (:documentation "A skeleton and its parts, held to a BUDGET of charged
   bytes (internal record of 2026-11-26)."))

(defun note-event (assembly event part)
  "Count EVENT (:BUILD, :REVIVE, :EVICT or :SPILL) of PART, and log it when
   the assembly keeps a log."
  (incf (getf (assembly-counts assembly)
              (ecase event (:build :builds) (:revive :revivals) (:evict :evictions) (:spill :spills))))
  (when (assembly-logging-p assembly)
    (push (list event (part-index part) (part-charge part)) (assembly-log assembly))))

(defun skeleton-includes (node)
  "The xi:include elements under NODE in document order, none looked into:
   an include's own children (its xi:fallback) are its part's concern."
  (loop for child in (dom:child-nodes node)
        when (xi-element-p child "include")
          collect child
        else when (eq (dom:node-type child) :element)
               append (skeleton-includes child)))

(defun make-lazy-assembly (source &key base-uri (budget most-positive-fixnum) spill-directory log)
  "The lazy assembly of SOURCE — a pathname or namestring, or an engine
   document — with nothing built: its skeleton copied by the core with no
   include wanted, a LAZY-PART for each skeleton include. BASE-URI (default:
   the file's, or the document's own) is what the includes resolve
   against. BUDGET bounds the resident parts' charges; SPILL-DIRECTORY is
   where edited and volatile parts are written before eviction (default: a
   directory of its own under the temporary directory, made when first
   needed). LOG T keeps every build, revival and eviction (ASSEMBLY-LOG)."
  (let* ((document (if (or (stringp source) (pathnamep source))
                       (dom:parse-file-with-base-uri source)
                       source))
         (base (let ((b (or base-uri
                            (and (or (stringp source) (pathnamep source))
                                 (namestring (truename source)))
                            (non-empty (dom:base-uri document)))))
                 (and b (namestring b))))
         (skeleton (process-document (make-instance 'skeleton-processor) document :base-uri base))
         (parts (loop for include in (skeleton-includes skeleton)
                      for index from 0
                      collect (make-instance 'lazy-part
                                             :index index :include include
                                             :volatile (remote-href-p (element-attribute include "href"))))))
    (make-instance 'lazy-assembly
                   :skeleton skeleton :base base :budget budget :logging log
                   :parts (coerce parts 'vector)
                   :spill-directory
                   (or spill-directory
                       (merge-pathnames
                        (format nil "cxv-lazy-assembly-~d-~d/" (host:unix-getpid)
                                (random 1099511627776 (make-random-state t)))
                        (uiop:temporary-directory))))))

(defun core-part (assembly part)
  "PART as eager resolution splices it: PROCESS-INCLUDE on its skeleton
   include into a fresh builder, fixups and fallback and all, under a
   processor that retains nothing; its base URI the assembly's, which the
   include resolved against."
  (let ((builder (dom:make-piece-builder))
        (base (assembly-base assembly)))
    (process-include (make-instance 'part-processor) builder (part-include part)
                     base (and base (list (cons (location-key base) nil))))
    (let ((document (dom:piece-builder-root builder)))
      (when base
        (setf (dom:base-uri document) base))
      document)))

(defun spill-path (assembly part)
  (merge-pathnames (format nil "part-~d.xml" (part-index part))
                   (assembly-spill-directory assembly)))

(defun spill-part (assembly part document)
  "Write DOCUMENT, PART's present life, to its spill file — its top-level
   items inside one wrapper element, since a part may have several, or
   text — and answer the file."
  (let ((path (spill-path assembly part))
        (builder (dom:make-piece-builder)))
    (dom:pb-start-element builder nil "spill" "")
    (dolist (item (dom:child-nodes document))
      (dom:pb-append-copy builder item))
    (dom:pb-end-element builder)
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede
                              :element-type '(unsigned-byte 8))
      (write-sequence (dom:piece-to-xml-octets (dom:piece-builder-root builder)) out))
    (note-event assembly :spill part)
    path))

(defun read-spill (assembly part)
  "PART's next life from its spill file: the wrapper's children copied
   into a fresh piece document, its base URI the assembly's."
  (let* ((spilled (dom:parse-file-with-base-uri (part-spill part)))
         (builder (dom:make-piece-builder)))
    (dolist (item (dom:child-nodes (document-element spilled)))
      (dom:pb-append-copy builder item))
    (let ((document (dom:piece-builder-root builder)))
      (when (assembly-base assembly)
        (setf (dom:base-uri document) (assembly-base assembly)))
      document)))

(defun build-part (assembly part)
  "A new life of PART, MOUNTED at its include (decision of 2026-11-25): from its
   spill file once it has one, charged what EVICT set from the life it
   wrote out; else by the core, charged the bound DOM:PIECE-DOCUMENT-BYTES
   gives its records — the same for every core build of one include."
  (let ((document (if (part-spill part)
                      (read-spill assembly part)
                      (let ((built (core-part assembly part)))
                        (setf (part-charge part) (nth-value 1 (dom:piece-document-bytes built)))
                        built))))
    (dom:mount-piece-document document (part-include part))
    document))

(defun evict (assembly part)
  "THE DECLARED RELEASE POINT (decision of 2026-11-25 (c)): PART's document dropped —
   written to its spill file first when an update edited it or no file
   backs it — kept only by a weak pointer, its charge taken off the
   assembly's resident sum and credited to the ledger that was charged for
   this life (DOM:METER-RELEASE). A PINNED part is refused: the evaluation
   still holds it. A part not resident is left as it is."
  (when (plusp (part-pins part))
    (xinclude-error "lazy assembly: part ~d is pinned (WITH-PART) and cannot be evicted"
                    (part-index part)))
  (let ((document (part-document part)))
    (when document
      (let ((spill (or (plusp (dom:piece-document-edits document))
                       (and (part-volatile-p part) (null (part-spill part))))))
        (when spill
          (setf (part-spill part) (spill-part assembly part document)))
        (when (part-charged part)
          (dom:meter-release (part-charged part) (part-charge part) "a lazy part"))
        (setf (part-charged part) nil
              (part-weak part) (host:make-weak-pointer document)
              (part-document part) nil)
        (decf (assembly-resident assembly) (part-charge part))
        (note-event assembly :evict part)
        ;; The next life, revived or read back from the spill, is charged
        ;; the bound of the life written out — one charge either way
        ;; (decision of 2026-11-25 (c), condition 3).
        (when spill
          (setf (part-charge part) (nth-value 1 (dom:piece-document-bytes document))))))
    nil))

(defun eviction-victim (assembly keep &optional ledger)
  "The resident part reached least recently that is neither KEEP nor
   pinned — charged to LEDGER, when one is given — or NIL. One clock tick a
   reach, so the order is total and the same on every run (decision of 2026-11-25
   (c), condition 1)."
  (let ((victim nil))
    (loop for part across (assembly-parts assembly)
          when (and (part-document part)
                    (not (eq part keep))
                    (zerop (part-pins part))
                    (or (null ledger) (eq (part-charged part) ledger))
                    (or (null victim) (< (part-tick part) (part-tick victim))))
            do (setf victim part))
    victim))

(defun make-room (assembly keep bytes)
  "Room for KEEP's BYTES, by sums alone (decision of 2026-11-25 (c), condition 1):
   victims evicted (EVICTION-VICTIM) while the resident sum and BYTES pass
   the budget, then, when KEEP is to be charged to the evaluation's ledger,
   victims that ledger was charged for while it has no room for BYTES.
   When every candidate is pinned the sum stays past the budget, and the
   ledger refuses or grants the ask as it stands."
  (loop while (> (+ (assembly-resident assembly) bytes) (assembly-budget assembly))
        do (let ((victim (eviction-victim assembly keep)))
             (if victim (evict assembly victim) (return))))
  (let ((ledger (dom:ledger-meter)))
    (when (and ledger (not (eq (part-charged keep) ledger)))
      (loop while (< (dom:meter-room ledger) bytes)
            do (let ((victim (eviction-victim assembly keep ledger)))
                 (if victim (evict assembly victim) (return)))))))

(defun charge-part (part)
  "PART's present life charged to the evaluation's ledger, unless that
   ledger already holds it (or none is kept): DOM:METER-ASK, refused
   quota-memory past the ceiling."
  (let ((ledger (dom:ledger-meter)))
    (when (and ledger (not (eq (part-charged part) ledger)))
      (dom:meter-ask (part-charge part) "a lazy part")
      (setf (part-charged part) ledger))))

(defun reach (assembly index)
  "Part INDEX's document, mounted at its include: resident; else REVIVED
   from its last copy while anything still holds it, or BUILT — either way
   charged its build's charge (decision of 2026-11-25 (c), condition 3), room made
   for it first (MAKE-ROOM). Charged to the evaluation's ledger once a
   life, and once more to each further evaluation that reaches it."
  (let ((part (aref (assembly-parts assembly) index)))
    (setf (part-tick part) (incf (assembly-clock assembly)))
    (let ((document (part-document part)))
      (unless document
        (let ((revived (and (part-weak part) (host:weak-pointer-value (part-weak part)))))
          (setf document (or revived (build-part assembly part)))
          (note-event assembly (if revived :revive :build) part)
          (make-room assembly part (part-charge part))
          (setf (part-document part) document
                (part-weak part) nil)
          (incf (assembly-resident assembly) (part-charge part))
          (setf (assembly-peak assembly) (max (assembly-peak assembly) (assembly-resident assembly)))))
      (charge-part part)
      document)))

(defmacro with-part ((var assembly index) &body body)
  "BODY with VAR bound to part INDEX's document (REACH), the part PINNED
   for BODY's extent: whatever BODY reaches meanwhile, it is not evicted
   nor its charge credited (decision of 2026-11-25 (c), condition 2). The host's
   declaration of what it holds; pins nest."
  (let ((a (gensym "ASSEMBLY")) (part (gensym "PART")) (k (gensym "INDEX")))
    `(let* ((,a ,assembly)
            (,k ,index)
            (,part (aref (assembly-parts ,a) ,k)))
       (incf (part-pins ,part))
       (unwind-protect (let ((,var (reach ,a ,k))) ,@body)
         (decf (part-pins ,part))))))

(defun assembly-part-index (assembly include)
  "The index of the part INCLUDE, a skeleton xi:include, stands for, or NIL."
  (position include (assembly-parts assembly) :key #'part-include))

(defun xml-id-elements (node)
  "(ID . ELEMENT) for every element at or under NODE carrying an xml:id, in
   document order — not looking into an xi:include, whose part has its own."
  (when (eq (dom:node-type node) :element)
    (let ((id (element-attribute node "id" +xml-namespace-uri+)))
      (append (and id (not (xi-element-p node "include")) (list (cons id node)))
              (unless (xi-element-p node "include")
                (loop for child in (dom:child-nodes node)
                      append (xml-id-elements child)))))))

(defun ensure-id-index (assembly)
  "The assembly's xml:id index, ID -> the skeleton's element or a part's
   index, the first in document order winning: built once, by reaching
   every part in turn, each pinned only while it is read (internal record of 2026-11-25 F2's
   cost: one reach of every part)."
  (or (assembly-id-index assembly)
      (let ((index (make-hash-table :test 'equal)))
        (loop for (id . element) in (loop for child in (dom:child-nodes (assembly-skeleton assembly))
                                          append (xml-id-elements child))
              do (unless (gethash id index) (setf (gethash id index) element)))
        (dotimes (k (length (assembly-parts assembly)))
          (with-part (document assembly k)
            (loop for (id) in (loop for child in (dom:child-nodes document)
                                    append (xml-id-elements child))
                  do (unless (gethash id index) (setf (gethash id index) k)))))
        (setf (assembly-id-index assembly) index))))

(defun assembly-id (assembly id)
  "The element of the assembly whose xml:id is ID, as fn:id over the merged
   document answers it — the skeleton's own, or a part's, reached — or
   NIL. Through the part-level index (ENSURE-ID-INDEX). fn:id itself, asked
   of a skeleton or a mounted part, searches that tree alone."
  (let ((entry (gethash id (ensure-id-index assembly))))
    (if (integerp entry)
        (cdr (assoc id (loop for child in (dom:child-nodes (reach assembly entry))
                             append (xml-id-elements child))
                    :test #'string=))
        entry)))

(defun merged-element-children (assembly node)
  "NODE's element children as the merged document has them: each skeleton
   include replaced by the element items of its part, reached."
  (loop for child in (dom:child-nodes node)
        when (eq (dom:node-type child) :element)
          append (if (xi-element-p child "include")
                     (remove :element (dom:child-nodes (reach assembly (assembly-part-index assembly child)))
                             :key #'dom:node-type :test-not #'eq)
                     (list child))))

(defun assembly-xpointer (assembly pointer)
  "The element an element() child sequence POINTER (XPointer element()
   Scheme §3, `element(/1/2/1)') identifies in the merged document, walked
   through the skeleton and into each part it crosses (reached), or NIL.
   XPOINTER:RESOLVE-POINTER-STRING over the skeleton would see the
   xi:include instead (internal record of 2026-11-25 C7(b))."
  (let* ((open (position #\( pointer))
         (close (position #\) pointer :from-end t))
         (steps (and open close (string= "element" (string-trim " " (subseq pointer 0 open)))
                     (mapcar #'parse-integer
                             (remove "" (uiop:split-string (subseq pointer (1+ open) close) :separator "/")
                                     :test #'string=))))
         (node (assembly-skeleton assembly)))
    (unless (and steps (char= #\/ (char pointer (1+ open))))
      (xinclude-error "lazy assembly: ~s is not an element() child sequence" pointer))
    (dolist (n steps node)
      (setf node (nth (1- n) (merged-element-children assembly node)))
      (unless node (return nil)))))
