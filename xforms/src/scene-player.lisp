;;;; xforms/src/scene-player.lisp — the HEADLESS scene player (internal record of 2026-11-15 H7;
;;;; the note docs/backlog/xforms-scene.xhtml §3.5).
;;;;
;;;; What a device player does, without a device: it applies scene frames
;;;; (scene-delta.rnc) to a retained tree by stable id and never holds truth.
;;;; It is the scene target for AI users, who read the tree as SVG or through
;;;; XPath, see each item's look and the keyed items they can act on, and act
;;;; through the producer as any player does, with events. It is also the
;;;; engine's own reference player. XSC1's test player stays independent of
;;;; it, so two CL players and the Swift one check one another.
;;;;
;;;; THE RULES, every player's (§3-§4):
;;;; - a full frame replaces the tree; any other must be the next revision,
;;;;   or it is refused whole (a gap: the player asks for a full frame);
;;;; - a frame is applied all or nothing: an op naming no item refuses it,
;;;;   and the tree is as it was;
;;;; - inserts may nest; `before' naming no sibling means last;
;;;; - the fold (SCENE-PLAYER-SVG) is the tree as one SVG document in §4.3's
;;;;   bytes, nested: the form every player's tree is compared in.

(in-package #:cl-xml-vocabularies-xforms)

(defstruct (scene-node (:copier nil))
  "One item: its SVG local name (a sensor's \"s:NODE\", internal record of 2026-11-26); its
   attributes as (QNAME . VALUE), s:id left out, in codepoint order; its own
   text; its parent's id; its children's ids in order."
  name (attrs '()) (text "") parent (children '()))

(defstruct (scene-player (:constructor make-scene-player ()) (:copier nil))
  "A headless player's retained tree: items by stable id, the root's id, and
   the revision of the last frame applied (-1 before any). And what is the
   player's own, never a frame's (scene-sensors.lisp, internal record of 2026-11-26): each
   sensor's state by id, and the ids of the sensors active now, which grab
   every pointer sample until the release."
  (nodes (make-hash-table :test #'equal)) (root nil) (revision -1)
  (sensors (make-hash-table :test #'equal)) (active '()))

(define-condition scene-frame-refused (error)
  ((reason :initarg :reason :reader scene-frame-refused-reason)
   (gap :initarg :gap :initform nil :reader scene-frame-refused-gap-p
        :documentation "True when the frame came after a missed one: ask the producer for a full frame."))
  (:report (lambda (c s) (format s "scene frame refused: ~a" (scene-frame-refused-reason c))))
  (:documentation "A frame a player will not apply (internal record of 2026-11-15 H7). Nothing of
   it has been applied when this is signalled."))

(defun scene-player-copy (player)
  "PLAYER's tree, copied deep enough that applying a frame to the copy leaves
   PLAYER as it was."
  (let ((copy (make-scene-player)))
    (maphash (lambda (id n)
               (setf (gethash id (scene-player-nodes copy))
                     (make-scene-node :name (scene-node-name n) :attrs (copy-list (scene-node-attrs n))
                                      :text (scene-node-text n) :parent (scene-node-parent n)
                                      :children (copy-list (scene-node-children n)))))
             (scene-player-nodes player))
    (setf (scene-player-root copy) (scene-player-root player)
          (scene-player-revision copy) (scene-player-revision player))
    copy))

(defun scene-element-attrs (e)
  "E's attributes as a frame spells them, s:id left out, in codepoint order."
  (sort (loop for a in (nav:attributes e)
              for uri = (nav:namespace-uri a) for local = (nav:local-name a)
              unless (and (equal uri +scene-namespace-uri+) (string= local "id"))
                collect (cons (if (equal uri +scene-namespace-uri+) (format nil "s:~a" local) local)
                              (nav:string-value a)))
        #'string< :key #'car))

(defun scene-player-op (player op)
  "Applies one op element OP to PLAYER (a working copy), or refuses."
  (let ((nodes (scene-player-nodes player)))
    (labels ((refuse (control &rest args)
               (error 'scene-frame-refused :reason (apply #'format nil control args)))
             (node (id)
               (or (and id (gethash id nodes)) (refuse "~a names no item: ~s" (nav:local-name op) id)))
             (place (id parent before)
               (let* ((p (node parent))
                      (kids (remove id (scene-node-children p) :test #'string=))
                      (at (and before (position before kids :test #'string=))))
                 (setf (scene-node-children p)
                       (if at (append (subseq kids 0 at) (list id) (subseq kids at)) (append kids (list id)))
                       (scene-node-parent (node id)) parent)))
             (detach (id)
               (let ((parent (scene-node-parent (node id))))
                 (when parent
                   (setf (scene-node-children (node parent))
                         (remove id (scene-node-children (node parent)) :test #'string=)))))
             (drop (id)
               (dolist (c (scene-node-children (node id))) (drop c))
               (remhash id nodes))
             (add (e parent)
               ;; an element and any it nests, each under its parent in order
               (let ((id (attr e "id" +scene-namespace-uri+)))
                 (unless id (refuse "an inserted element with no s:id"))
                 (when (gethash id nodes) (detach id) (drop id))
                 (setf (gethash id nodes)
                       ;; a sensor is named s:NODE, an SVG element by its local name (internal record of 2026-11-26)
                       (make-scene-node :name (if (equal (nav:namespace-uri e) +scene-namespace-uri+)
                                                  (format nil "s:~a" (nav:local-name e))
                                                  (nav:local-name e))
                                        :attrs (scene-element-attrs e) :parent parent
                                        :text (format nil "~{~a~}"
                                                      (loop for n in (nav:child-nodes e)
                                                            when (eq (nav:node-type n) :text)
                                                              collect (nav:string-value n)))))
                 (dolist (c (element-children e)) (add c id) (place (attr c "id" +scene-namespace-uri+) id nil))
                 id)))
      (let ((name (nav:local-name op)) (id (attr op "id")))
        (cond ((string= name "insert")
               (let* ((e (or (first (element-children op)) (refuse "an insert with no element")))
                      (parent (attr op "parent")))
                 (when parent (node parent))
                 (let ((new (add e parent)))
                   (if parent
                       (place new parent (attr op "before"))
                       (setf (scene-player-root player) new)))))
              ((string= name "remove")
               (node id) (detach id) (drop id)
               (when (equal (scene-player-root player) id) (setf (scene-player-root player) nil)))
              ((string= name "set")
               (let* ((n (node id)) (q (attr op "name")) (v (attr op "value"))
                      (rest (remove q (scene-node-attrs n) :key #'car :test #'string=)))
                 (setf (scene-node-attrs n) (sort (if v (acons q v rest) rest) #'string< :key #'car))))
              ((string= name "content") (setf (scene-node-text (node id)) (nav:string-value op)))
              ((string= name "move")
               (node id) (detach id) (place id (attr op "parent") (attr op "before")))
              ((string= name "stroke") nil)
              (t (refuse "an op the delta vocabulary does not have: ~a" name)))))))

(defun scene-player-apply (player frame)
  "Applies FRAME (a frame's text) to PLAYER, all or nothing, and returns
   PLAYER. A full frame replaces the tree; any other must be the next
   revision. Refused (SCENE-FRAME-REFUSED, PLAYER unchanged) on a gap, an op
   naming no item, or text that is not a frame."
  (let* ((doc (handler-case (nav:parse-xml (coerce frame '(simple-array character (*))))
                (error (c) (error 'scene-frame-refused :reason (format nil "not XML: ~a" c)))))
         (f (first (element-children doc))))
    (unless (and f (string= (nav:local-name f) "frame") (equal (nav:namespace-uri f) +scene-namespace-uri+))
      (error 'scene-frame-refused :reason "not a scene frame"))
    (let ((full (equal (attr f "full") "true"))
          (revision (or (ignore-errors (parse-integer (attr f "revision")))
                        (error 'scene-frame-refused :reason "a frame with no revision"))))
      (unless (or full (= revision (1+ (scene-player-revision player))))
        (error 'scene-frame-refused :gap t
                                    :reason (format nil "revision ~d after ~d: a frame was missed; ask for a full frame"
                                                    revision (scene-player-revision player))))
      (let ((work (if full (make-scene-player) (scene-player-copy player))))
        (dolist (op (element-children f)) (scene-player-op work op))
        (setf (scene-player-nodes player) (scene-player-nodes work)
              (scene-player-root player) (scene-player-root work)
              (scene-player-revision player) revision)
        player))))

(defun scene-player-items (player)
  "PLAYER's tree as scene items (ID PARENT NAME ATTRS TEXT), document order:
   the form FORM-SCENE returns and SCENE-RESOLVED-STYLES reads."
  (let ((out '()) (nodes (scene-player-nodes player)))
    (labels ((walk (id)
               (let ((n (gethash id nodes)))
                 (push (list id (scene-node-parent n) (scene-node-name n) (scene-node-attrs n) (scene-node-text n)) out)
                 (mapc #'walk (scene-node-children n)))))
      (when (scene-player-root player) (walk (scene-player-root player))))
    (nreverse out)))

(defun scene-player-svg (player)
  "PLAYER's tree as one SVG document, the FOLD: §4.3's bytes, nested. The root
   declares xmlns:s then xmlns:svg; each element's attributes, s:id among them,
   in codepoint order; text before children; an element with neither
   self-closes. \"\" before any frame."
  (let ((nodes (scene-player-nodes player)))
    (with-output-to-string (o)
      (labels ((w (id rootp)
                 (let* ((n (gethash id nodes))
                        ;; a sensor's name is qualified already, s:NODE (internal record of 2026-11-26)
                        (q (if (find #\: (scene-node-name n)) (scene-node-name n) (format nil "svg:~a" (scene-node-name n)))))
                   (format o "<~a" q)
                   (when rootp
                     (format o " xmlns:s=\"~a\" xmlns:svg=\"~a\"" +scene-namespace-uri+ +svg-namespace-uri+))
                   (dolist (a (sort (acons "s:id" id (copy-list (scene-node-attrs n))) #'string< :key #'car))
                     (format o " ~a=\"~a\"" (car a) (scene-escape (cdr a) t)))
                   (if (or (scene-node-children n) (plusp (length (scene-node-text n))))
                       (progn (write-string ">" o)
                              (write-string (scene-escape (scene-node-text n) nil) o)
                              (dolist (c (scene-node-children n)) (w c nil))
                              (format o "</~a>" q))
                       (write-string "/>" o)))))
        (when (scene-player-root player) (w (scene-player-root player) t))))))

(defun scene-player-looks (player)
  "Each item's resolved look (SCENE-RESOLVED-STYLES): a hash from id to an
   alist of the style subset's properties."
  (scene-resolved-styles (scene-player-items player)))

(defun scene-player-query (player xpath)
  "XPATH evaluated over PLAYER's fold, the prefixes svg and s bound: how a
   headless user reads the scene, e.g. \"//svg:*[@s:key = 'nodes@2']//svg:text\"."
  (eval:evaluate-xpath xpath
                       :environment (eval:make-environment
                                     :context-item (nav:parse-xml (coerce (scene-player-svg player) '(simple-array character (*))))
                                     :namespace-bindings (list (cons "svg" +svg-namespace-uri+) (cons "s" +scene-namespace-uri+)))))

(defun scene-player-keyed (player)
  "The items a user can act on: one plist per item with an s:key, in
   document order — :key (the feed key events go back to), :id, :element,
   :label (its s:label, NIL for none: internal record of 2026-11-15 H8) and :text (its own text
   and its descendants', joined)."
  (let ((nodes (scene-player-nodes player)))
    (labels ((text (id)
               (let ((n (gethash id nodes)))
                 (format nil "~a~{~a~}" (scene-node-text n) (mapcar #'text (scene-node-children n))))))
      (loop for (id nil name attrs) in (scene-player-items player)
            for key = (cdr (assoc "s:key" attrs :test #'string=))
            when key collect (list :key key :id id :element name
                                   :label (cdr (assoc "s:label" attrs :test #'string=))
                                   :text (text id))))))

;;; ------------------------------------------------------------ a session
;;; A producer and a headless player, joined as a device and the image are:
;;; every frame the producer writes is applied, so the player's tree is what
;;; a device would show. Events go to the producer exactly as a device sends
;;; them (SCENE-HANDLE-EVENTS): the session has no other way in.

(defstruct (scene-session (:constructor %make-scene-session))
  "A producer, the player it feeds, and every frame sent, oldest first."
  producer (player (make-scene-player)) (frames '()))

(defun scene-session-take (session frame)
  (scene-player-apply (scene-session-player session) frame)
  (setf (scene-session-frames session) (append (scene-session-frames session) (list frame)))
  frame)

(defun make-scene-session (fm &key substrate)
  "A session on FM (and SUBSTRATE, for an SVG-hosted form): its first frame
   already applied."
  (let ((session (%make-scene-session :producer (make-scene-producer fm :substrate substrate))))
    (scene-session-take session (scene-first-frame (scene-session-producer session)))
    session))

(defun scene-session-send (session events)
  "EVENTS, an events document's text, sent to the producer; the frame
   answering it applied to the player and returned."
  (scene-session-take session (scene-handle-events (scene-session-producer session) events)))

(defun scene-session-act (session verb key &optional value)
  "One FORM-CONTROLLER-ACTION verb as a device sends it (:set-value KEY VALUE,
   :activate KEY, :set-index KEY INDEX), through SCENE-SESSION-SEND."
  (scene-session-send
   session
   (format nil "<events xmlns=\"~a\" after-revision=\"~d\">~a</events>"
           +scene-namespace-uri+ (scene-player-revision (scene-session-player session))
           (ecase verb
             (:set-value (format nil "<set-value key=\"~a\">~a</set-value>" (scene-escape key t) (scene-escape (or value "") nil)))
             (:activate (format nil "<activate key=\"~a\"/>" (scene-escape key t)))
             (:set-index (format nil "<set-index key=\"~a\" index=\"~d\"/>" (scene-escape key t) value))))))

(defun scene-session-resync (session)
  "A full frame of the producer's current scene at its current revision
   (SCENE-FULL-FRAME), applied: what a player does after a gap."
  (scene-session-take session (scene-full-frame (scene-session-producer session))))
