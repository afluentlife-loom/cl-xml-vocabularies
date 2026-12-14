;;;; size-contracts.lisp — declared exact counts, checked at a boundary
;;;;
;;;; STREAMED VALIDATION, STEP W: THE SIZE CONTRACT (the x86-64 Linux machine day10 item 01,
;;;; 2026-10-22; docs/backlog/size-contracts.xhtml, its "As built" section,
;;;; which is this file's public API). Every boundary can carry a request
;;;; with contract: the consumer states a counting CONVENTION, the producer
;;;; answers with the counts it claims EXACT under it, or refuses ("can't
;;;; honor convention X" — never a guess). The consumer then counts what it
;;;; reads and checks the claim:
;;;;
;;;;   too many   the moment a count passes its declared value (the scan
;;;;              stops there instead of growing)
;;;;   too few    at the end of the read (where truncation shows)
;;;;
;;;; A mismatch is one more published condition beside W1's
;;;; STREAMED-VALIDITY-VIOLATION family (streamed-violations.lisp), a
;;;; SIZE-CONTRACT-MISMATCH, and the contract's failure dial decides what
;;;; it does: :WARN (the default: a SIZE-CONTRACT-WARNING, and the read goes
;;;; on with the actual count), :ERROR (under *STRICT-READINGS*: the
;;;; condition is signalled as an error), or :RESTARTS, where a handler
;;;; picks among the restarts the contract's trust offers, exactly as W1's
;;;; handler does:
;;;;
;;;;   ABORT                  always (CL's symbol) — the read stops:
;;;;                          SIZE-CONTRACT-ABORTED
;;;;   CONTINUE-WITH-ACTUAL   trusted only — the claim is dropped and the
;;;;                          read goes on counting nothing against it
;;;;   RE-READ-WITHOUT-CLAIM  when the input can be read again — the
;;;;                          boundary reads it again with no contract
;;;;
;;;; Advisory ESTIMATES are a different thing and are not modelled here:
;;;; SCAFFOLD-COLUMNS-RESERVE's reservation from the byte length stays
;;;; unchecked.
;;;;
;;;; THE INTERNAL BOUNDARIES (this file's second half). Inside the engine
;;;; both sides are engine code, so a mismatch is an engine bug, and the
;;;; contract is a consistency check between components that count
;;;; separately: the producing store DECLARES from its columns (a kind
;;;; scan of the scaffold or the piece table), the consuming stage CHECKS
;;;; through the navigator it reads with (CHILD-NODES, ATTRIBUTES,
;;;; STRING-VALUE). Only at *SAFETY* 2 and above (CURRENT-SAFETY, read once
;;;; per parse, per serialization and per piece builder); below it nothing
;;;; is counted. The boundaries checked:
;;;;
;;;;   :PARSE-SCAFFOLD            the tree parse's scaffold, against the
;;;;                              navigator a transform reads it with
;;;;   :TRANSFORM-PIECE-BUILDER   a scaffold subtree the transform copies
;;;;                              into the piece builder (the blit),
;;;;                              against the piece records it laid down
;;;;   :PIECE-BUILDER-SERIALIZER  a piece document handed to the
;;;;                              serializer, against the navigator the
;;;;                              serializer reads it with

(in-package #:cl-xml-vocabularies/dom)

;;; ------------------------------------------------------------------
;;; The convention

(defparameter +size-quantities+
  '(:document :element :attribute :text :comment :processing-instruction
    :names :content-octets)
  "The quantities convention xdm-nodes/1 can claim exact: nodes of each of
   the six kinds it counts; distinct expanded names (URI, local) of
   elements and attributes; content octets, the UTF-8 length of text,
   comment and PI data and attribute values.")

(defparameter +size-conventions+
  '(("xdm-nodes" 1 (nil :strip-all)))
  "(PROFILE VERSION VARIANTS) per convention a producer here can honour.
   xdm-nodes/1 (docs/backlog/size-contracts.xhtml): the unit is the XDM
   node, never the storage record. Namespace nodes are not counted and a
   namespace declaration is no attribute; adjacent character data is one
   text node and there is no empty one; no whitespace is stripped. A
   variant that strips names its policy: :STRIP-ALL, written
   xdm-nodes/1+strip-all, is a parse that dropped every whitespace-only
   text node.")

(define-condition size-convention-unknown (error)
  ((convention :initarg :convention :reader size-convention-unknown-convention))
  (:report (lambda (c s)
             (format s "no producer here honours the counting convention ~s (known: ~{~a~^, ~})"
                     (size-convention-unknown-convention c)
                     (loop for (profile version variants) in +size-conventions+
                           append (loop for v in variants
                                        collect (size-convention-name profile version v))))))
  (:documentation "A contract named a convention no producer here honours:
   the refusal, at the contract's making, rather than a count under a
   convention nobody agreed."))

(defun size-convention-name (profile version &optional variant)
  "The convention's name as a contract carries it: `xdm-nodes/1', or
   `xdm-nodes/1+strip-all' for a variant."
  (format nil "~a/~d~@[+~(~a~)~]" profile version variant))

(defun %parse-size-convention (name)
  "NAME's (PROFILE VERSION VARIANT), refused with SIZE-CONVENTION-UNKNOWN
   when no row of +SIZE-CONVENTIONS+ has it."
  (loop for (profile version variants) in +size-conventions+
        do (loop for variant in variants
                 when (string= name (size-convention-name profile version variant))
                   do (return-from %parse-size-convention (list profile version variant))))
  (error 'size-convention-unknown :convention name))

;;; ------------------------------------------------------------------
;;; The contract object

(defstruct (size-contract (:conc-name size-contract-)
                          (:constructor %make-size-contract))
  "A request with contract at one boundary: the CONVENTION (its name,
   profile and version), the CLAIMS (a plist, quantity -> the count
   declared exact), the FAILURE-MODE dial (:WARN, :ERROR or :RESTARTS),
   the TRUST the restarts are offered under, whether the input is
   REREADABLE, the HANDLER that picks a restart under :RESTARTS, and the
   BOUNDARY it stands at (a keyword, carried into the condition)."
  (convention "xdm-nodes/1" :type string)
  (claims '() :type list)
  (failure-mode :warn :type (member :warn :error :restarts))
  (trusted nil)
  (rereadable nil)
  (handler nil)
  (boundary nil))

(defun make-size-contract (&key (convention "xdm-nodes/1") claims
                                (failure-mode (if *strict-readings* :error :warn))
                                trusted rereadable handler boundary)
  "A SIZE-CONTRACT. CONVENTION must be one a producer here honours
   (SIZE-CONVENTION-UNKNOWN otherwise); every key of CLAIMS must be one of
   its quantities (+SIZE-QUANTITIES+). FAILURE-MODE defaults by the
   beyond-the-REC rule: :WARN, and :ERROR under *STRICT-READINGS*. Trust
   only tightens inward, as W1's: TRUSTED is ANDed with *STREAMED-TRUST*."
  (%parse-size-convention convention)
  (loop for (quantity count) on claims by #'cddr
        do (unless (member quantity +size-quantities+)
             (error "~s is not a quantity of the size convention ~a (~{~(~s~)~^ ~})"
                    quantity convention +size-quantities+))
           (check-type count (integer 0)))
  (%make-size-contract :convention convention :claims (copy-list claims)
                       :failure-mode failure-mode
                       :trusted (and trusted *streamed-trust* t)
                       :rereadable (and rereadable t)
                       :handler handler :boundary boundary))

;;; ------------------------------------------------------------------
;;; The mismatch as a published condition

(define-condition size-contract-mismatch (error)
  ((convention :initarg :convention :reader size-mismatch-convention)
   (quantity :initarg :quantity :reader size-mismatch-quantity)
   (declared :initarg :declared :reader size-mismatch-declared)
   (actual :initarg :actual :reader size-mismatch-actual)
   (boundary :initarg :boundary :reader size-mismatch-boundary)
   (direction :initarg :direction :reader size-mismatch-direction)
   (offered :initarg :offered :initform '() :reader size-mismatch-offered))
  (:report (lambda (c s)
             (format s "size contract ~a at ~(~s~): ~(~a~) ~:[fell short: ~d at the end, declared ~d~;passed its declared count: ~d so far, declared ~d~]~@[; offered: ~{~(~a~)~^, ~}~]"
                     (size-mismatch-convention c) (size-mismatch-boundary c)
                     (size-mismatch-quantity c)
                     (eq (size-mismatch-direction c) :excess)
                     (size-mismatch-actual c) (size-mismatch-declared c)
                     (size-mismatch-offered c))))
  (:documentation "A count that broke a size contract's claim (step W,
   beside W1's STREAMED-VALIDITY-VIOLATION family). CONVENTION and
   QUANTITY say what was counted, DECLARED the claim, ACTUAL the count so
   far (DIRECTION :EXCESS, raised the moment it passed DECLARED) or at the
   end (:SHORTFALL), BOUNDARY where. OFFERED the restarts, under
   :RESTARTS; none under :ERROR."))

(defmethod streamed-violation-offered ((c size-contract-mismatch))
  ;; one chooser for both families (%CHOOSE-STREAMED-RESTART)
  (size-mismatch-offered c))

(define-condition size-contract-warning (warning)
  ((mismatch :initarg :mismatch :reader size-contract-warning-mismatch))
  (:report (lambda (c s)
             (format s "~a — continuing with the actual count"
                     (size-contract-warning-mismatch c))))
  (:documentation "A SIZE-CONTRACT-MISMATCH under the failure mode :WARN:
   the claim is dropped and the read goes on with the actual count."))

(define-condition size-contract-aborted (error)
  ((mismatch :initarg :mismatch :reader size-contract-aborted-mismatch))
  (:report (lambda (c s)
             (format s "read aborted: ~a" (size-contract-aborted-mismatch c))))
  (:documentation "A read stopped by the ABORT restart of a
   SIZE-CONTRACT-MISMATCH; MISMATCH is the condition."))

(defun offered-size-contract-restarts (&key trusted rereadable)
  "The restarts a size-contract mismatch is offered, in order: ABORT
   always; CONTINUE-WITH-ACTUAL when TRUSTED (accepting a count the claim
   did not predict is the consumer's call only for a producer it trusts);
   RE-READ-WITHOUT-CLAIM when the input is REREADABLE."
  (append '(abort)
          (and trusted '(continue-with-actual))
          (and rereadable '(re-read-without-claim))))

(defun signal-size-contract-mismatch (contract quantity declared actual direction)
  "Raise the mismatch by CONTRACT's failure dial, and return what is to be
   done — :CONTINUE-WITH-ACTUAL, :RE-READ-WITHOUT-CLAIM or :ABORT — and the
   condition.
   :WARN warns and answers :CONTINUE-WITH-ACTUAL; :ERROR signals the
   condition as an error; :RESTARTS offers OFFERED-SIZE-CONTRACT-RESTARTS
   and lets the contract's HANDLER pick (%CHOOSE-STREAMED-RESTART, W1's:
   NIL picks the first offered, ABORT; a name not offered is
   STREAMED-RESTART-NOT-OFFERED)."
  (let* ((mode (size-contract-failure-mode contract))
         (offered (if (eq mode :restarts)
                      (offered-size-contract-restarts
                       :trusted (size-contract-trusted contract)
                       :rereadable (size-contract-rereadable contract))
                      '()))
         (condition (make-condition 'size-contract-mismatch
                                    :convention (size-contract-convention contract)
                                    :quantity quantity :declared declared :actual actual
                                    :boundary (size-contract-boundary contract)
                                    :direction direction :offered offered)))
    (values
     (ecase mode
       (:warn (warn 'size-contract-warning :mismatch condition) :continue-with-actual)
       (:error (error condition))
       (:restarts
        (let ((handler (size-contract-handler contract)))
          (handler-bind ((size-contract-mismatch
                           (lambda (c) (when (eq c condition) (%choose-streamed-restart c handler)))))
            (restart-case (error condition)
              (abort ()
                :report "Stop the read at the mismatch."
                :test (lambda (c) (declare (ignore c)) (member 'abort offered))
                :abort)
              (continue-with-actual ()
                :report "Drop the claim and go on with the actual count."
                :test (lambda (c) (declare (ignore c)) (member 'continue-with-actual offered))
                :continue-with-actual)
              (re-read-without-claim ()
                :report "Read the input again with no contract."
                :test (lambda (c) (declare (ignore c)) (member 're-read-without-claim offered))
                :re-read-without-claim))))))
     condition)))

;;; ------------------------------------------------------------------
;;; The consumer's count: a tally checked as it grows

(defstruct (size-tally (:constructor %make-size-tally (contract open)))
  "What a consumer has counted under CONTRACT so far: COUNTS, one per
   quantity of +SIZE-QUANTITIES+; NAMES, the expanded names seen; OPEN, the
   claims still in force (a plist — a claim answered CONTINUE-WITH-ACTUAL
   leaves it)."
  contract
  (counts (make-array (length +size-quantities+) :initial-element 0))
  (names (make-hash-table :test 'equal))
  open)

(defun make-size-tally (contract)
  (%make-size-tally contract (copy-list (size-contract-claims contract))))

(defun size-tally-count (tally quantity)
  (aref (size-tally-counts tally) (position quantity +size-quantities+)))

(defun %size-tally-mismatch (tally quantity declared actual direction)
  "Raise the mismatch and do what its answer says: drop QUANTITY's claim,
   leave for the boundary's re-read (a THROW to TALLY,
   CALL-WITH-SIZE-CONTRACT's catch), or stop (SIZE-CONTRACT-ABORTED)."
  (multiple-value-bind (answer condition)
      (signal-size-contract-mismatch (size-tally-contract tally) quantity declared actual direction)
    (ecase answer
      (:continue-with-actual (remf (size-tally-open tally) quantity))
      (:re-read-without-claim (throw tally :re-read-without-claim))
      (:abort (error 'size-contract-aborted :mismatch condition)))))

(defun size-tally-add (tally quantity &optional (n 1))
  "Count N more of QUANTITY; the moment the count passes a claim still in
   force, the mismatch (:EXCESS)."
  (let* ((i (position quantity +size-quantities+))
         (count (incf (aref (size-tally-counts tally) i) n))
         (declared (getf (size-tally-open tally) quantity)))
    (when (and declared (> count declared))
      (%size-tally-mismatch tally quantity declared count :excess))
    count))

(defun size-tally-close (tally)
  "The end of the read: every claim still in force whose count fell short
   is the mismatch (:SHORTFALL)."
  (loop for (quantity declared) on (copy-list (size-tally-open tally)) by #'cddr
        for count = (size-tally-count tally quantity)
        when (and (getf (size-tally-open tally) quantity) (< count declared))
          do (%size-tally-mismatch tally quantity declared count :shortfall))
  tally)

(defun call-with-size-contract (contract consume &key reread)
  "Run CONSUME with a tally under CONTRACT, closing the tally after it;
   with CONTRACT NIL, CONSUME with NIL. A RE-READ-WITHOUT-CLAIM answer
   abandons the read and calls REREAD (default: CONSUME with NIL), whose
   values are returned."
  (if (null contract)
      (funcall consume nil)
      (let ((tally (make-size-tally contract)))
        (catch tally
          (return-from call-with-size-contract
            (multiple-value-prog1 (funcall consume tally)
              (size-tally-close tally))))
        (if reread (funcall reread) (funcall consume nil)))))

;;; ------------------------------------------------------------------
;;; Counting through the navigator (the consumer's side)

(defun %utf8-octet-length (string)
  (loop for ch across string
        for code = (char-code ch)
        sum (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))))

(defun %size-tally-name (tally node)
  (let ((key (cons (or (namespace-uri node) "") (local-name node))))
    (unless (gethash key (size-tally-names tally))
      (setf (gethash key (size-tally-names tally)) t)
      (size-tally-add tally :names))))

(defun %size-tally-content (tally node)
  (let ((octets (%utf8-octet-length (string-value node))))
    (when (plusp octets) (size-tally-add tally :content-octets octets))
    octets))

(defun size-tally-walk (tally node)
  "Count NODE's subtree into TALLY under xdm-nodes/1, reading it only
   through the navigator: attributes by ATTRIBUTES, children by
   CHILD-NODES, content by STRING-VALUE. Adjacent text children are one
   node and an empty one none, whatever the store keeps."
  (ecase (node-type node)
    (:document
     (size-tally-add tally :document)
     (%size-tally-children tally node))
    (:element
     (size-tally-add tally :element)
     (%size-tally-name tally node)
     (dolist (a (attributes node))
       (size-tally-add tally :attribute)
       (%size-tally-name tally a)
       (%size-tally-content tally a))
     (%size-tally-children tally node))
    (:attribute
     (size-tally-add tally :attribute)
     (%size-tally-name tally node)
     (%size-tally-content tally node))
    (:text (when (plusp (%size-tally-content tally node)) (size-tally-add tally :text)))
    ((:comment :processing-instruction)
     (size-tally-add tally (node-type node))
     (%size-tally-content tally node))
    (:namespace nil)))

(defun %size-tally-children (tally node)
  (let ((in-text nil))
    (dolist (child (child-nodes node))
      (if (eq (node-type child) :text)
          (when (plusp (%size-tally-content tally child))
            (unless in-text (size-tally-add tally :text))
            (setf in-text t))
          (progn (setf in-text nil)
                 (size-tally-walk tally child))))))

;;; ------------------------------------------------------------------
;;; Declaring from the columns (the producers' side)

(defun %size-claims (counts names)
  (loop for quantity in +size-quantities+
        for i from 0
        nconc (list quantity (if (eq quantity :names) (hash-table-count names) (aref counts i)))))

(defmacro %with-size-counts ((add name) &body body)
  "BODY with (ADD QUANTITY &optional N) and (NAME URI LOCAL) counting into
   fresh counts; returns the claims plist."
  (let ((counts (gensym "COUNTS")) (names (gensym "NAMES")))
    `(let ((,counts (make-array (length +size-quantities+) :initial-element 0))
           (,names (make-hash-table :test 'equal)))
       (flet ((,add (quantity &optional (n 1))
                (incf (aref ,counts (position quantity +size-quantities+)) n))
              (,name (uri local)
                (setf (gethash (cons (or uri "") local) ,names) t)))
         (declare (ignorable #',add #',name))
         ,@body)
       (%size-claims ,counts ,names))))

(defun %merged-text-records (kinds next-sibling lens start end)
  "The text records in [START, END) that continue a text node begun by an
   earlier sibling: a non-empty text whose previous non-empty sibling,
   with only empty texts between, is text. A hash, or NIL when none.
   NEXT-SIBLING, a function of a record, is the backend's own reader of
   that link (internal record of 2026-12-08: the scaffold's SD-NEXT-SIBLING)."
  (declare (type function next-sibling))
  (let ((merged nil))
    (loop for i from start below end
          when (and (= (aref kinds i) 3) (plusp (aref lens i)))
            do (loop for n = (funcall next-sibling i) then (funcall next-sibling n)
                     while (and (/= n -1) (= (aref kinds n) 3))
                     do (when (plusp (aref lens n))
                          (setf (gethash n (or merged (setf merged (make-hash-table)))) t)
                          (return))))
    merged))

(defun scaffold-size-convention (doc)
  "The convention DOC's records are counted under: xdm-nodes/1, or its
   strip-all variant for a parse that dropped whitespace-only text."
  (size-convention-name "xdm-nodes" 1 (and (not (sd-source-verbatim-p doc)) :strip-all)))

(defun scaffold-size-declaration (doc &key (start 0) (end (fill-pointer (sd-kinds doc))))
  "The scaffold's claims under xdm-nodes/1 for its records [START, END) —
   the whole document, or one element's subtree — read from its COLUMNS
   (kinds, names, content lengths), never through the navigator."
  (let ((kinds (sd-kinds doc)) (lens (sd-content-lens doc))
        (strings (sd-name-strings doc)) (uris (sd-uri-ids doc)) (locals (sd-local-ids doc)))
    (let ((merged (%merged-text-records kinds (lambda (i) (sd-next-sibling doc i)) lens start end)))
      (%with-size-counts (add name)
        (loop for i from start below end
              for kind = (aref kinds i)
              for len = (aref lens i)
              do (case kind
                   (0 (add :document))
                   ((1 2) (add (if (= kind 1) :element :attribute))
                    (name (svref strings (aref uris i)) (svref strings (aref locals i)))
                    (when (= kind 2) (add :content-octets len)))
                   (3 (when (plusp len)
                        (add :content-octets len)
                        (unless (and merged (gethash i merged)) (add :text))))
                   (4 (add :comment) (add :content-octets len))
                   (5 (add :processing-instruction) (add :content-octets len))))))))

(defun piece-size-declaration (doc)
  "The piece table's claims under xdm-nodes/1 for its whole document, read
   from its COLUMNS — or NIL and the reason when it cannot honour the
   convention from them: a document whose child lists an edit changed
   (a card) holds records no longer in the tree. A tombstoned attribute
   (kind 6) is no node; a detached top's record 0 is a container, not a
   document node."
  (when (plusp (fill-pointer (pd-cards doc)))
    (return-from piece-size-declaration
      (values nil "an edited piece document: its columns hold records no longer in the tree")))
  (let* ((kinds (pd-kinds doc)) (lens (pd-content-lens doc)) (ids (pd-name-ids doc))
         (qnames (pd-qnames doc)) (count (pd-record-count doc))
         (merged (%merged-text-records kinds (lambda (i) (aref (pd-next-siblings doc) i)) lens 0 count)))
    (%with-size-counts (add name)
      (loop for i from 0 below count
            for kind = (aref kinds i)
            for len = (aref lens i)
            do (case kind
                 (0 (unless (and (= i 0) (pd-detached-top-p doc)) (add :document)))
                 ((1 2) (add (if (= kind 1) :element :attribute))
                  (let ((q (aref qnames (aref ids i)))) (name (third q) (second q)))
                  (when (= kind 2) (add :content-octets len)))
                 (3 (when (plusp len)
                      (add :content-octets len)
                      (unless (and merged (gethash i merged)) (add :text))))
                 (4 (add :comment) (add :content-octets len))
                 (5 (add :processing-instruction) (add :content-octets len)))))))

;;; ------------------------------------------------------------------
;;; The internal boundaries

(defvar *internal-size-contract-policy* nil
  "The failure dial at the engine's INTERNAL size-contract boundaries:
   NIL (the default) by the beyond-the-REC rule, :WARN or :ERROR under
   *STRICT-READINGS*; :WARN or :ERROR; or a FUNCTION, meaning :RESTARTS
   with it as the handler (it receives the SIZE-CONTRACT-MISMATCH and
   answers a restart's name, as W1's handler does). Read on the consumer's
   thread, where the boundaries are checked.")

(defun size-contracts-checked-p ()
  "Does the engine check its internal size contracts? At *SAFETY* 2 and
   above (CURRENT-SAFETY): the engine checking itself."
  (>= (current-safety) 2))

(defun %internal-size-contract (claims convention boundary &key rereadable)
  "The contract at an internal BOUNDARY: CLAIMS under CONVENTION, the
   producer trusted (it is the engine's own stage), the dial
   *INTERNAL-SIZE-CONTRACT-POLICY*'s."
  (let ((policy *internal-size-contract-policy*))
    (make-size-contract :convention convention :claims claims :boundary boundary
                        :trusted t :rereadable rereadable
                        :failure-mode (cond ((functionp policy) :restarts)
                                            (policy policy)
                                            (*strict-readings* :error)
                                            (t :warn))
                        :handler (and (functionp policy) policy))))

(defun check-parsed-size-contract (node handler window)
  "Parse -> scaffold: NODE, the document a tree parse returns, its
   scaffold's column count declared and checked against the navigator a
   transform reads it with. Not for a parse that drove a HANDLER or read
   through a WINDOW (whose records do not stay). Re-reading is reading it
   again through the navigator, unchecked. Returns NODE."
  (when (and (null handler) (null window) (size-contracts-checked-p))
    (let ((doc (sn-document node)))
      (call-with-size-contract
       (%internal-size-contract (scaffold-size-declaration doc) (scaffold-size-convention doc)
                                :parse-scaffold :rereadable t)
       (lambda (tally) (when tally (size-tally-walk tally node))))))
  node)

(defun pb-blit-checked (builder slice copy-namespaces)
  "Transform -> piece builder: SLICE's subtree blitted into BUILDER
   (PB-BLIT), and, when BUILDER was made at *SAFETY* 2 or above, the
   scaffold's column count for the subtree declared and checked against
   the piece records the blit laid down, read through the navigator.
   Re-reading without the claim rolls the blit back and copies the
   subtree by the walk (PB-WALK-COPY), the other reading of it."
  (if (not (pb-size-checked builder))
      (pb-blit builder slice :copy-namespaces copy-namespaces)
      (let ((scaffold (sn-document slice))
            (mark (pb-checkpoint builder)))
        (call-with-size-contract
         (%internal-size-contract (scaffold-size-declaration scaffold
                                                             :start (sn-index slice)
                                                             :end (sn-subtree-end slice))
                                  (scaffold-size-convention scaffold)
                                  :transform-piece-builder :rereadable t)
         (lambda (tally)
           (pb-blit builder slice :copy-namespaces copy-namespaces)
           (when tally (size-tally-walk tally (pb-last-appended-node builder))))
         :reread (lambda ()
                   (pb-rollback builder mark)
                   (pb-walk-copy builder slice copy-namespaces nil))))))

(defun check-serializer-size-contract (node)
  "Piece builder -> serializer: NODE, when it is a piece document's
   document node, its column count declared and checked against the
   navigator the serializer reads it with, before a byte is written. A
   document the piece table cannot declare (PIECE-SIZE-DECLARATION's
   refusal) and any other node pass unchecked. Re-reading is serializing
   with no claim. Returns NODE."
  (when (and (= (pn-index node) 0)
             (not (pd-detached-top-p (pn-document node)))
             (size-contracts-checked-p))
    (let ((claims (piece-size-declaration (pn-document node))))
      (when claims
        (call-with-size-contract
         (%internal-size-contract claims (size-convention-name "xdm-nodes" 1)
                                  :piece-builder-serializer :rereadable t)
         (lambda (tally) (when tally (size-tally-walk tally node)))))))
  node)
