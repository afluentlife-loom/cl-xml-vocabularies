;;;; src/relaxng/patterns.lisp — the SIMPLE RELAX NG pattern algebra and its
;;;; validation by DERIVATIVES.
;;;;
;;;; James Clark, "An algorithm for RELAX NG validation"
;;;; (https://relaxng.org/jclark/derivative.html): the pattern that remains
;;;; after matching a node is computed from the pattern before it, so an
;;;; instance validates when the pattern left after its root element is
;;;; NULLABLE. It assumes a SIMPLIFIED schema (RELAX NG §4, simplify.lisp):
;;;; only the constructors below, every element reached through a define,
;;;; refs replaced by the element patterns themselves (so the graph may be
;;;; cyclic through element content, and only there).
;;;;
;;;; Patterns are INTERNED (hash-consed) except ELEMENT patterns, which are
;;;; unique per define and filled in after construction — the one place the
;;;; graph cycles. Interning makes the smart constructors' identity tests
;;;; (choice of a pattern with itself) EQ, and memoization cheap.

(in-package #:cl-xml-vocabularies/relaxng)

;;; ---------------------------------------------------------------------------
;;; Name classes (RELAX NG §6.2.x name-class semantics), as plain lists:
;;;   (:any-name)            (:any-name-except NC)
;;;   (:name NS LOCAL)       (:ns-name NS)       (:ns-name-except NS NC)
;;;   (:nc-choice NC1 NC2)

(defun nc-contains (nc ns local)
  "Does name class NC contain the name {NS}LOCAL?"
  (ecase (first nc)
    (:any-name t)
    (:any-name-except (not (nc-contains (second nc) ns local)))
    (:name (and (string= (second nc) ns) (string= (third nc) local)))
    (:ns-name (string= (second nc) ns))
    (:ns-name-except (and (string= (second nc) ns) (not (nc-contains (third nc) ns local))))
    (:nc-choice (or (nc-contains (second nc) ns local) (nc-contains (third nc) ns local)))))

;;; ---------------------------------------------------------------------------
;;; Patterns

(defstruct (pat (:constructor %make-pat (kind a b id)) (:copier nil) (:predicate pat-p))
  (kind nil :type keyword)
  (a nil)          ; first child / name class / datatype
  (b nil)          ; second child / content / params / (value . context)
  (id 0 :type fixnum))

(defmethod print-object ((p pat) s)
  (print-unreadable-object (p s) (format s "~(~a~) #~d" (pat-kind p) (pat-id p))))

(defvar *pattern-ids* 0)
(defvar *interned* (make-hash-table :test 'equal)
  "(KIND A-KEY B-KEY) -> pattern. Rebound per schema by COMPILE-SCHEMA.")

(defun %key (x) (if (pat-p x) (pat-id x) x))

(defun %intern (kind a b)
  (let ((k (list kind (%key a) (%key b))))
    (or (gethash k *interned*)
        (setf (gethash k *interned*) (%make-pat kind a b (incf *pattern-ids*))))))

(defvar *empty*) (defvar *not-allowed*) (defvar *text*)

(defun %init-atoms ()
  (setf *empty* (%intern :empty nil nil)
        *not-allowed* (%intern :not-allowed nil nil)
        *text* (%intern :text nil nil)))

(defun p-empty () *empty*)
(defun p-not-allowed () *not-allowed*)
(defun p-text () *text*)
(defun not-allowed-p (p) (eq p *not-allowed*))
(defun empty-p (p) (eq p *empty*))

;;; SMART CONSTRUCTORS — Clark's identities: notAllowed annihilates a group,
;;; is the unit of a choice; empty is the unit of a group and an interleave.

(defun p-choice (p1 p2)
  (cond ((not-allowed-p p1) p2)
        ((not-allowed-p p2) p1)
        ((eq p1 p2) p1)
        ;; one level of deduplication: choice(a, choice(a, b)) is choice(a, b)
        ((and (eq (pat-kind p2) :choice) (or (eq (pat-a p2) p1) (eq (pat-b p2) p1))) p2)
        ((and (eq (pat-kind p1) :choice) (or (eq (pat-a p1) p2) (eq (pat-b p1) p2))) p1)
        (t (%intern :choice p1 p2))))

(defun p-group (p1 p2)
  (cond ((or (not-allowed-p p1) (not-allowed-p p2)) *not-allowed*)
        ((empty-p p1) p2)
        ((empty-p p2) p1)
        (t (%intern :group p1 p2))))

(defun p-interleave (p1 p2)
  (cond ((or (not-allowed-p p1) (not-allowed-p p2)) *not-allowed*)
        ((empty-p p1) p2)
        ((empty-p p2) p1)
        (t (%intern :interleave p1 p2))))

(defun p-after (p1 p2)
  (cond ((or (not-allowed-p p1) (not-allowed-p p2)) *not-allowed*)
        (t (%intern :after p1 p2))))

(defun p-one-or-more (p)
  (if (not-allowed-p p) *not-allowed* (%intern :one-or-more p nil)))

(defun p-list (p) (if (not-allowed-p p) *not-allowed* (%intern :list p nil)))
(defun p-attribute (nc p) (%intern :attribute nc p))
(defun p-data (dt params) (%intern :data dt params))
(defun p-data-except (dt params except) (%intern :data-except (cons dt params) except))
(defun p-value (dt value context) (%intern :value dt (cons value context)))

(defun p-element (nc)
  "A fresh ELEMENT pattern; its content is set by SET-ELEMENT-CONTENT. Not
   interned: an element pattern is identified by the define it came from."
  (%make-pat :element nc nil (incf *pattern-ids*)))
(defun set-element-content (el p) (setf (pat-b el) p) el)

;;; ---------------------------------------------------------------------------
;;; nullable

(defun nullable (p)
  (ecase (pat-kind p)
    ((:empty :text) t)
    ((:not-allowed :attribute :element :list :data :data-except :value :after) nil)
    (:choice (or (nullable (pat-a p)) (nullable (pat-b p))))
    ((:group :interleave) (and (nullable (pat-a p)) (nullable (pat-b p))))
    (:one-or-more (nullable (pat-a p)))))

;;; ---------------------------------------------------------------------------
;;; Datatypes (datatypes.lisp supplies them): a datatype is a DT struct with
;;; ALLOWS (value params context -> boolean) and EQUAL (v1 cx1 v2 cx2 -> boolean).

(defun dt-allows* (dt params value cx) (funcall (dt-allows dt) value params cx))
(defun dt-equal* (dt v1 cx1 v2 cx2) (funcall (dt-equal dt) v1 cx1 v2 cx2))

(defun whitespace-char-p (c) (member c '(#\Space #\Tab #\Newline #\Return)))
(defun whitespace-p (s) (every #'whitespace-char-p s))

;;; ---------------------------------------------------------------------------
;;; Derivatives. CX is the element node supplying the namespace context
;;; (for QName-valued datatypes).

(defun text-deriv (cx p s)
  (ecase (pat-kind p)
    (:choice (p-choice (text-deriv cx (pat-a p) s) (text-deriv cx (pat-b p) s)))
    (:interleave (p-choice (p-interleave (text-deriv cx (pat-a p) s) (pat-b p))
                           (p-interleave (pat-a p) (text-deriv cx (pat-b p) s))))
    (:group (let ((q (p-group (text-deriv cx (pat-a p) s) (pat-b p))))
              (if (nullable (pat-a p)) (p-choice q (text-deriv cx (pat-b p) s)) q)))
    (:after (p-after (text-deriv cx (pat-a p) s) (pat-b p)))
    ;; group(textDeriv p s, choice(OneOrMore p, Empty)) — the ONEORMORE,
    ;; not its body: with the body a repeated token matched at most twice
    ;; (spectest case 281, "x x x x")
    (:one-or-more (p-group (text-deriv cx (pat-a p) s) (p-choice p *empty*)))
    (:text *text*)
    (:value (if (dt-equal* (pat-a p) (car (pat-b p)) (cdr (pat-b p)) s cx) *empty* *not-allowed*))
    (:data (if (dt-allows* (pat-a p) (pat-b p) s cx) *empty* *not-allowed*))
    (:data-except (if (and (dt-allows* (car (pat-a p)) (cdr (pat-a p)) s cx)
                           (not (nullable (text-deriv cx (pat-b p) s))))
                      *empty* *not-allowed*))
    (:list (if (nullable (list-deriv cx (pat-a p) (split-whitespace s))) *empty* *not-allowed*))
    ((:empty :not-allowed :attribute :element) *not-allowed*)))

(defun split-whitespace (s)
  (let ((out '()) (start nil))
    (loop for i from 0 below (length s)
          for c = (char s i)
          do (if (whitespace-char-p c)
                 (when start (push (subseq s start i) out) (setf start nil))
                 (unless start (setf start i))))
    (when start (push (subseq s start) out))
    (nreverse out)))

(defun list-deriv (cx p tokens)
  (if (null tokens) p (list-deriv cx (text-deriv cx p (first tokens)) (rest tokens))))

(defun apply-after (f p)
  "Apply F to the second argument of every AFTER in P (a choice of afters)."
  (ecase (pat-kind p)
    (:after (p-after (pat-a p) (funcall f (pat-b p))))
    (:choice (p-choice (apply-after f (pat-a p)) (apply-after f (pat-b p))))
    (:not-allowed *not-allowed*)))

(defun start-tag-open-deriv (p ns local)
  (ecase (pat-kind p)
    (:choice (p-choice (start-tag-open-deriv (pat-a p) ns local)
                       (start-tag-open-deriv (pat-b p) ns local)))
    (:element (if (nc-contains (pat-a p) ns local) (p-after (pat-b p) *empty*) *not-allowed*))
    (:interleave (p-choice (apply-after (lambda (q) (p-interleave q (pat-b p)))
                                        (start-tag-open-deriv (pat-a p) ns local))
                           (apply-after (lambda (q) (p-interleave (pat-a p) q))
                                        (start-tag-open-deriv (pat-b p) ns local))))
    (:one-or-more (apply-after (lambda (q) (p-group q (p-choice p *empty*)))
                               (start-tag-open-deriv (pat-a p) ns local)))
    (:group (let ((x (apply-after (lambda (q) (p-group q (pat-b p)))
                                  (start-tag-open-deriv (pat-a p) ns local))))
              (if (nullable (pat-a p))
                  (p-choice x (start-tag-open-deriv (pat-b p) ns local))
                  x)))
    (:after (apply-after (lambda (q) (p-after q (pat-b p)))
                         (start-tag-open-deriv (pat-a p) ns local)))
    ((:empty :not-allowed :text :attribute :list :data :data-except :value) *not-allowed*)))

(defun value-match (cx p s)
  "An attribute's value S against its pattern P: whitespace also matches a
   nullable pattern (an empty attribute value where empty is allowed)."
  (or (and (nullable p) (whitespace-p s))
      (nullable (text-deriv cx p s))))

(defun att-deriv (cx p att)
  "ATT is (NS LOCAL VALUE)."
  (destructuring-bind (ns local value) att
    (ecase (pat-kind p)
      (:after (p-after (att-deriv cx (pat-a p) att) (pat-b p)))
      (:choice (p-choice (att-deriv cx (pat-a p) att) (att-deriv cx (pat-b p) att)))
      ((:group :interleave)
       (let ((ctor (if (eq (pat-kind p) :group) #'p-group #'p-interleave)))
         (p-choice (funcall ctor (att-deriv cx (pat-a p) att) (pat-b p))
                   (funcall ctor (pat-a p) (att-deriv cx (pat-b p) att)))))
      (:one-or-more (p-group (att-deriv cx (pat-a p) att) (p-choice p *empty*)))
      (:attribute (if (and (nc-contains (pat-a p) ns local) (value-match cx (pat-b p) value))
                      *empty* *not-allowed*))
      ((:empty :not-allowed :text :element :list :data :data-except :value) *not-allowed*))))

(defun start-tag-close-deriv (p)
  (ecase (pat-kind p)
    (:after (p-after (start-tag-close-deriv (pat-a p)) (pat-b p)))
    (:choice (p-choice (start-tag-close-deriv (pat-a p)) (start-tag-close-deriv (pat-b p))))
    (:group (p-group (start-tag-close-deriv (pat-a p)) (start-tag-close-deriv (pat-b p))))
    (:interleave (p-interleave (start-tag-close-deriv (pat-a p)) (start-tag-close-deriv (pat-b p))))
    (:one-or-more (p-one-or-more (start-tag-close-deriv (pat-a p))))
    (:attribute *not-allowed*)
    ((:empty :not-allowed :text :element :list :data :data-except :value) p)))

(defun end-tag-deriv (p)
  (ecase (pat-kind p)
    (:choice (p-choice (end-tag-deriv (pat-a p)) (end-tag-deriv (pat-b p))))
    (:after (if (nullable (pat-a p)) (pat-b p) *not-allowed*))
    ((:empty :not-allowed :text :group :interleave :one-or-more :attribute :element
      :list :data :data-except :value) *not-allowed*)))

;;; Instance nodes: (:element NS LOCAL ATTS CHILDREN CX) and (:text STRING),
;;; built by INSTANCE-TREE from the engine's DOM.

(defun child-deriv (cx p node)
  "CX is the parent element's namespace context, used by a text child."
  (ecase (first node)
    (:text (text-deriv cx p (second node)))
    (:element
     (destructuring-bind (ns local atts children cx) (rest node)
       (let* ((p1 (start-tag-open-deriv p ns local))
              (p2 (reduce (lambda (q a) (att-deriv cx q a)) atts :initial-value p1))
              (p3 (start-tag-close-deriv p2))
              (p4 (children-deriv cx p3 children)))
         (end-tag-deriv p4))))))

(defun children-deriv (cx p children)
  (cond
    ((null children) (children-deriv cx p (list (list :text ""))))
    ((and (null (rest children)) (eq (first (first children)) :text))
     (let* ((s (second (first children)))
            (p1 (text-deriv cx p s)))
       (if (whitespace-p s) (p-choice p p1) p1)))
    (t (reduce (lambda (q c)
                 (if (and (eq (first c) :text) (whitespace-p (second c))) q (child-deriv cx q c)))
               children :initial-value p))))

(defun matches-p (p instance)
  "Does the instance tree (its root element node) match start pattern P?"
  (nullable (child-deriv nil p instance)))

;;; ---------------------------------------------------------------------------
;;; The first failure, for a human (afl-lead E4, 2026-10-25). VALIDATE's
;;; answer is MATCHES-P's; only when that is NIL does FIRST-FAILURE walk the
;;; instance again, derivative by derivative in CHILD-DERIV's order, and stop
;;; at the first step whose derivative is notAllowed — Clark's algorithm makes
;;; that step the first place the instance leaves the grammar. What the
;;; grammar EXPECTED there is read off the pattern BEFORE the step.

(defun nc-string (nc)
  "Name class NC as text: a name as {NS}LOCAL (LOCAL in no namespace)."
  (flet ((qn (ns local) (if (string= ns "") local (format nil "{~a}~a" ns local))))
    (ecase (first nc)
      (:any-name "*")
      (:any-name-except (format nil "* except ~a" (nc-string (second nc))))
      (:name (qn (second nc) (third nc)))
      (:ns-name (qn (second nc) "*"))
      (:ns-name-except (format nil "~a except ~a" (qn (second nc) "*") (nc-string (third nc))))
      (:nc-choice (format nil "~a | ~a" (nc-string (second nc)) (nc-string (third nc)))))))

(defun pattern-expected-starts (p)
  "What P can match NEXT, as sorted strings: the name of each element a
   start tag could open (START-TAG-OPEN-DERIV's reach — a group's second
   half only past a nullable first), and `text' / `data NAME' / `value
   \"V\"' / `list' where character content could. An AFTER answers for its
   content, the part still open."
  (let ((out '()))
    (labels ((walk (p)
               (case (pat-kind p)
                 ((:choice :interleave) (walk (pat-a p)) (walk (pat-b p)))
                 (:group (walk (pat-a p)) (when (nullable (pat-a p)) (walk (pat-b p))))
                 ((:one-or-more :after) (walk (pat-a p)))
                 (:element (pushnew (nc-string (pat-a p)) out :test #'string=))
                 (:text (pushnew "text" out :test #'string=))
                 (:data (pushnew (format nil "data ~a" (dt-name (pat-a p))) out :test #'string=))
                 (:data-except (pushnew (format nil "data ~a" (dt-name (car (pat-a p)))) out :test #'string=))
                 (:value (pushnew (format nil "value ~s" (car (pat-b p))) out :test #'string=))
                 (:list (pushnew "list" out :test #'string=)))))
      (walk p))
    (sort out #'string<)))

(defun pattern-expected-attributes (p)
  "The attribute names P still holds, sorted — ATT-DERIV's reach: what an
   attribute that did not match could have been. (Which of them a start
   tag cannot close without is PATTERN-REQUIRED-ATTRIBUTES.)"
  (let ((out '()))
    (labels ((walk (p)
               (case (pat-kind p)
                 ((:choice :group :interleave) (walk (pat-a p)) (walk (pat-b p)))
                 ((:one-or-more :after) (walk (pat-a p)))
                 (:attribute (pushnew (nc-string (pat-a p)) out :test #'string=)))))
      (walk p))
    (sort out #'string<)))

(defun pattern-required-attributes (p)
  "The attribute names P cannot close its start tag without, sorted: a
   choice requires nothing when either branch closes (START-TAG-CLOSE-DERIV
   is not notAllowed), else what both may; a group or interleave requires
   what either half does."
  (let ((out '()))
    (labels ((closes-p (q) (not (not-allowed-p (start-tag-close-deriv q))))
             (walk (p)
               (case (pat-kind p)
                 (:attribute (pushnew (nc-string (pat-a p)) out :test #'string=))
                 (:choice (unless (or (closes-p (pat-a p)) (closes-p (pat-b p)))
                            (walk (pat-a p)) (walk (pat-b p))))
                 ((:group :interleave) (walk (pat-a p)) (walk (pat-b p)))
                 ((:one-or-more :after) (walk (pat-a p))))))
      (walk p))
    (sort out #'string<)))

(defun validation-failure (path problem found expected)
  "The failure plist FIRST-FAILURE answers: (:PATH P :PROBLEM K :FOUND F
   :EXPECTED (E …) :MESSAGE M). PATH names the element as /a[1]/b[2]
   (local names, the position among same-named siblings); PROBLEM is one of
   :ELEMENT-NOT-ALLOWED, :ATTRIBUTE-NOT-ALLOWED (its name, or its value),
   :MISSING-ATTRIBUTE, :TEXT-NOT-ALLOWED (or not of the datatype) and
   :INCOMPLETE-CONTENT (the element ended where more was required)."
  (list :path path :problem problem :found found :expected expected
        :message (format nil "at ~a: ~a~@[ ~a~]; the grammar expected ~:[nothing here~;~:*~{~a~^, ~}~]"
                         path
                         (ecase problem
                           (:element-not-allowed "element not allowed:")
                           (:attribute-not-allowed "attribute not allowed, or its value does not match:")
                           (:missing-attribute "a required attribute is missing")
                           (:text-not-allowed "text not allowed, or not of the datatype:")
                           (:incomplete-content "the element ended before its content was complete"))
                         found expected)))

(defun %text-excerpt (s)
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
    (format nil "~s" (if (> (length s) 40) (concatenate 'string (subseq s 0 40) "…") s))))

(defun %diagnose-element (p node path)
  "CHILD-DERIV of the element NODE (at PATH) from P, step by step:
   (VALUES FAILURE PATTERN) — the first step that left notAllowed as a
   VALIDATION-FAILURE, else NIL and the derivative CHILD-DERIV computes."
  (destructuring-bind (ns local atts children cx) (rest node)
    (let ((p1 (start-tag-open-deriv p ns local)))
      (when (not-allowed-p p1)
        (return-from %diagnose-element
          (validation-failure path :element-not-allowed (nc-string (list :name ns local))
                              (pattern-expected-starts p))))
      (let ((p2 p1))
        (dolist (a atts)
          (let ((q (att-deriv cx p2 a)))
            (when (not-allowed-p q)
              (return-from %diagnose-element
                (validation-failure path :attribute-not-allowed
                                    (format nil "~a=~s" (nc-string (list :name (first a) (second a))) (third a))
                                    (pattern-expected-attributes p2))))
            (setf p2 q)))
        (let ((p3 (start-tag-close-deriv p2)))
          (when (not-allowed-p p3)
            (return-from %diagnose-element
              (validation-failure path :missing-attribute nil (pattern-required-attributes p2))))
          (multiple-value-bind (failure p4) (%diagnose-children cx p3 children path)
            (when failure (return-from %diagnose-element failure))
            (let ((p5 (end-tag-deriv p4)))
              (if (not-allowed-p p5)
                  (validation-failure path :incomplete-content nil (pattern-expected-starts p4))
                  (values nil p5)))))))))

(defun %diagnose-children (cx p children path)
  "CHILDREN-DERIV's cases, in its order, with each element child diagnosed
   at PATH/local[n]: (VALUES FAILURE PATTERN)."
  (flet ((text-step (q s)
           (let ((q1 (text-deriv cx q s)))
             (if (whitespace-p s)
                 (values nil (p-choice q q1))
                 (if (not-allowed-p q1)
                     (validation-failure path :text-not-allowed (%text-excerpt s) (pattern-expected-starts q))
                     (values nil q1))))))
    (cond
      ((null children) (text-step p ""))
      ((and (null (rest children)) (eq (first (first children)) :text))
       (text-step p (second (first children))))
      (t (let ((q p) (seen '()))
           (dolist (c children (values nil q))
             (cond ((and (eq (first c) :text) (whitespace-p (second c))))
                   ((eq (first c) :text)
                    (let ((q1 (text-deriv cx q (second c))))
                      (when (not-allowed-p q1)
                        (return (validation-failure path :text-not-allowed (%text-excerpt (second c))
                                                    (pattern-expected-starts q))))
                      (setf q q1)))
                   (t (let* ((key (list (second c) (third c)))
                             (entry (or (assoc key seen :test #'equal)
                                        (car (push (cons key 0) seen))))
                             (n (incf (cdr entry))))
                        (multiple-value-bind (failure q1)
                            (%diagnose-element q c (format nil "~a/~a[~d]" path (third c) n))
                          (when failure (return failure))
                          (setf q q1)))))))))))

(defun first-failure (p instance)
  "The first place the instance tree INSTANCE (its root element node)
   leaves start pattern P, as a VALIDATION-FAILURE plist, or NIL when it
   matches. Its steps are MATCHES-P's own derivatives, so it fails exactly
   where MATCHES-P does; an instance whose every step stays allowed but
   whose last pattern is not nullable — which a root's end tag never
   leaves — is reported :INCOMPLETE-CONTENT at the root."
  (let ((root-path (format nil "/~a[1]" (third instance))))
    (multiple-value-bind (failure q) (%diagnose-element p instance root-path)
      (cond (failure failure)
            ((nullable q) nil)
            (t (validation-failure root-path :incomplete-content nil (pattern-expected-starts q)))))))
