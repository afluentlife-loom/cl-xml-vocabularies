;;;; tools/upstream-threads/upstream-threads.lisp — re-engaging the QT4CG
;;;; threads the engine's draft readings follow, in one command (internal record of 2026-11-06 S2).
;;;;
;;;;   tools/upstream-threads/check.sh            ; live: CHANGED / TOUCHED / UNCHANGED per thread
;;;;   (upstream-threads:check)                   ; the same, in an image
;;;;   (upstream-threads:self-test)               ; offline, on fixtures/recorded: ((OK NAME DETAIL) ...)
;;;;   (upstream-threads:drift)                   ; the list against the errata's Upstream blocks
;;;;
;;;; THE DATA is threads.tsv beside this file: each tracked URL with its state
;;;; as last checked. docs/xslt-40-draft-errata.md's **Upstream** blocks say,
;;;; for each, what changes in the engine when it resolves; a CHANGED line
;;;; names those errata items, so re-engaging starts there.
;;;;
;;;; READ-ONLY. Every request is a GET: `gh api PATH' (gh's own authenticated
;;;; read, no token of ours), or, when gh is absent or not authenticated,
;;;; `curl' of the public API with no token at all — and the run says which.
;;;; Nothing here can comment, react, label or open anything.
;;;;
;;;; JSON is read by the engine's own fn:parse-json (cl-xml-vocabularies/impl),
;;;; so the tool needs no jq and no JSON library of its own.

(unless (find-package "com.afluentlife.fn")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(defpackage #:upstream-threads
  (:use #:cl)
  (:export #:check #:self-test #:drift #:drift-self-test #:read-threads #:main))

(in-package #:upstream-threads)

(defparameter *here*
  (make-pathname :name nil :type nil :defaults (or *load-truename* *compile-file-truename*))
  "tools/upstream-threads/, where this file, threads.tsv and fixtures/ are.")

(defparameter *repo-root* (merge-pathnames "../../" *here*)
  "The repository root, two directories above this file.")

(defun parse-json (text)
  "TEXT read by the engine's fn:parse-json: an XDM map, a vector for an
   array, NIL for null."
  (funcall (find-symbol "parse-json" "com.afluentlife.fn") text))

(defun jget (value &rest keys)
  "VALUE's member at KEYS, a string key of a map or an index (from 0) of an
   array at each step; NIL when any step has none."
  (let ((get (find-symbol "get" "com.afluentlife.map")))
    (dolist (k keys value)
      (setf value (cond ((null value) nil)
                        ((integerp k) (and (vectorp value) (not (stringp value))
                                           (< k (length value)) (aref value k)))
                        (t (ignore-errors (funcall get value k))))))))

(defun split-tabs (line)
  "LINE's TAB-separated fields."
  (loop with start = 0
        for tab = (position #\Tab line :start start)
        collect (subseq line start tab)
        while tab
        do (setf start (1+ tab))))

(defun read-threads (&optional (path (merge-pathnames "threads.tsv" *here*)))
  "threads.tsv's rows as plists (:url :kind :state :comments :updated :linked
   :checked :errata), comment and blank lines skipped."
  (with-open-file (s path :external-format :utf-8)
    (loop for line = (read-line s nil)
          while line
          unless (or (zerop (length (string-trim " " line))) (char= (char line 0) #\#))
            collect (destructuring-bind (url kind state comments updated linked checked errata)
                        (split-tabs line)
                      (list :url url :kind kind :state state :comments comments :updated updated
                            :linked linked :checked checked :errata errata)))))

(defun api-paths (row)
  "The GitHub API paths ROW is observed through, as (KEY . PATH); NIL for
   minutes, which are fetched by URL."
  (let* ((url (getf row :url))
         (tail (subseq url (length "https://github.com/qt4cg/qtspecs/")))
         (slash (position #\/ tail))
         (what (subseq tail 0 slash))
         (rest (subseq tail (1+ slash))))
    (cond ((string= (getf row :kind) "issue")
           (list (cons :item (format nil "repos/qt4cg/qtspecs/issues/~a" rest))
                 (cons :timeline (format nil "repos/qt4cg/qtspecs/issues/~a/timeline?per_page=100" rest))))
          ((string= (getf row :kind) "pull")
           (list (cons :item (format nil "repos/qt4cg/qtspecs/pulls/~a" rest))))
          ((string= (getf row :kind) "source")
           (assert (string= what "blob"))
           (list (cons :item (format nil "repos/qt4cg/qtspecs/commits?path=~a&per_page=1"
                                     (subseq rest (1+ (position #\/ rest))))))))))

(defun fixture-name (path)
  "The fixture file a request PATH (an API path, or a minutes URL without its
   scheme) is answered from offline: / ? & = each an underscore."
  (substitute-if #\_ (lambda (c) (find c "/?&=")) path))

(defun gh-authenticated-p ()
  "Does `gh auth status' succeed? NIL when gh is absent."
  (ignore-errors
   (zerop (nth-value 2 (uiop:run-program (list "gh" "auth" "status")
                                         :output nil :error-output nil :ignore-error-status t)))))

(defun live-fetcher (transport)
  "A function of (KIND PATH) answering one GET over TRANSPORT, :gh or :curl:
   for :api the JSON text of the GitHub API's PATH, for :minutes the HTTP
   status of the URL PATH (a HEAD) as a string. Signals an error when the
   request fails."
  (lambda (kind path)
    (multiple-value-bind (out err code)
        (uiop:run-program
         (ecase kind
           (:api (if (eq transport :gh)
                     (list "gh" "api" "--method" "GET" path)
                     (list "curl" "-sS" "-f" "-H" "Accept: application/vnd.github+json"
                           (format nil "https://api.github.com/~a" path))))
           (:minutes (list "curl" "-sS" "-o" "/dev/null" "-w" "%{http_code}" "-I" path)))
         :output :string :error-output :string :ignore-error-status t)
      (unless (zerop code)
        (error "GET ~a failed (~a, exit ~a): ~a" path transport code (string-trim '(#\Newline) err)))
      out)))

(defun fixture-fetcher (dir)
  "A function of (KIND PATH) answering from the files of DIR (FIXTURE-NAME):
   PATH's .json for :api, its .status for :minutes (the URL without its
   scheme). No network."
  (lambda (kind path)
    (let ((name (if (eql 0 (search "https://" path)) (subseq path (length "https://")) path)))
      (uiop:read-file-string
       (merge-pathnames (format nil "~a.~a" (fixture-name name) (if (eq kind :api) "json" "status")) dir)))))

(defun linked-prs (timeline)
  "The PRs that cross-reference an issue, from its TIMELINE (a parsed array),
   as sorted NUMBER:STATE:merged|unmerged strings; \"-\" for none."
  (let ((prs (remove-duplicates
              (loop for i from 0 below (length timeline)
                    for event = (aref timeline i)
                    for pr = (jget event "source" "issue" "pull_request")
                    when (and (equal (jget event "event") "cross-referenced") pr)
                      collect (format nil "~d:~a:~:[unmerged~;merged~]"
                                      (round (jget event "source" "issue" "number"))
                                      (jget event "source" "issue" "state")
                                      (jget pr "merged_at")))
              :test #'string=)))
    (if prs (format nil "~{~a~^,~}" (sort prs #'string<)) "-")))

(defun observe (row fetch)
  "ROW's thread as read through FETCH now: a plist of :state :comments
   :updated :linked, each a string in threads.tsv's spelling."
  (let ((kind (getf row :kind)))
    (if (string= kind "minutes")
        (list :state (string-trim '(#\Space #\Newline) (funcall fetch :minutes (getf row :url)))
              :comments "-" :updated "-" :linked "-")
        (let* ((paths (api-paths row))
               (item (parse-json (funcall fetch :api (cdr (assoc :item paths))))))
          (cond ((string= kind "source")
                 (list :state (jget item 0 "sha") :comments "-"
                       :updated (jget item 0 "commit" "committer" "date") :linked "-"))
                (t
                 (list :state (if (and (string= kind "pull") (jget item "merged_at"))
                                  "merged"
                                  (jget item "state"))
                       :comments (format nil "~d" (round (jget item "comments")))
                       :updated (jget item "updated_at")
                       :linked (if (string= kind "issue")
                                   (linked-prs (parse-json (funcall fetch :api (cdr (assoc :timeline paths)))))
                                   "-"))))))))

(defun compare-row (row seen)
  "ROW's recorded state against SEEN (OBSERVE's plist): (values VERDICT
   DIFFERENCES), VERDICT :changed when the state, the comment count or the
   linked PRs differ, :touched when only the update time does (a label, an
   edited post), else :unchanged; DIFFERENCES as `FIELD recorded -> seen'."
  (let ((diffs (loop for field in '(:state :comments :linked :updated)
                     unless (equal (getf row field) (getf seen field))
                       collect (format nil "~(~a~) ~a -> ~a" field (getf row field) (getf seen field)))))
    (values (cond ((null diffs) :unchanged)
                  ((and (= 1 (length diffs)) (string/= (getf row :updated) (getf seen :updated))) :touched)
                  (t :changed))
            diffs)))

(defun check (&key (fetch nil fetch-p) (threads (read-threads)) (stream *standard-output*))
  "Every thread of THREADS observed through FETCH (default: live, gh when it
   is authenticated, else curl of the public API, said which) and compared
   with its recorded row. Prints one line per thread, a CHANGED or TOUCHED
   line naming the errata items to re-engage. Returns (values CHANGED
   TOUCHED ERRORS)."
  (unless fetch-p
    (let ((transport (if (gh-authenticated-p) :gh :curl)))
      (format stream "~&transport: ~:[curl of the public API, no token sent (gh is absent or not authenticated: GitHub allows 60 unauthenticated requests an hour)~;gh api (gh's own authenticated read)~]~%"
              (eq transport :gh))
      (setf fetch (live-fetcher transport))))
  (let ((changed 0) (touched 0) (errors 0))
    (dolist (row threads)
      (handler-case
          (multiple-value-bind (verdict diffs) (compare-row row (observe row fetch))
            (case verdict
              (:changed (incf changed))
              (:touched (incf touched)))
            (format stream "~&~:@(~a~) ~a~@[ — ~{~a~^; ~}~]~:[~; — re-engage: docs/xslt-40-draft-errata.md item(s) ~a~]~%"
                    verdict (getf row :url) diffs (not (eq verdict :unchanged)) (getf row :errata)))
        (error (e)
          (incf errors)
          (format stream "~&ERROR ~a — ~a~%" (getf row :url) e))))
    (format stream "~&upstream-threads: ~d thread(s), ~d changed, ~d touched, ~d error(s) since the recorded check (~{~a~^, ~})~%"
            (length threads) changed touched errors
            (remove-duplicates (mapcar (lambda (r) (getf r :checked)) threads) :test #'string=))
    (values changed touched errors)))

(defun planted-fetcher (base path from to)
  "BASE answering as it does, except that PATH's text has FROM replaced by TO
   (once; an error when FROM is absent, so a plant that misses is loud)."
  (lambda (kind p)
    (let ((text (funcall base kind p)))
      (if (string= p path)
          (let ((at (search from text)))
            (unless at (error "planted-fetcher: ~s not in ~a" from path))
            (concatenate 'string (subseq text 0 at) to (subseq text (+ at (length from)))))
          text))))

(defun self-test (&key (fixtures (merge-pathnames "fixtures/recorded/" *here*)))
  "CHECK proves itself offline on FIXTURES, the threads as recorded: every
   thread UNCHANGED, and each planted change found — a new comment, a state
   change, a cross-referencing PR merged, a new commit to the tracked source
   — and an update time alone TOUCHED. A list of (OK NAME DETAIL)."
  (let* ((base (fixture-fetcher fixtures))
         (i2926 "repos/qt4cg/qtspecs/issues/2926")
         (t2926 "repos/qt4cg/qtspecs/issues/2926/timeline?per_page=100")
         (i2943 "repos/qt4cg/qtspecs/issues/2943")
         (src "repos/qt4cg/qtspecs/commits?path=specifications/xslt-40/src/xslt.xml&per_page=1"))
    (flet ((run (fetch)
             (let ((out (make-string-output-stream)))
               (multiple-value-bind (changed touched errors) (check :fetch fetch :stream out)
                 (list changed touched errors (get-output-stream-string out))))))
      (destructuring-bind (c0 t0 e0 out0) (run base)
        (cons (list (and (zerop c0) (zerop t0) (zerop e0)) "the recorded fixtures read UNCHANGED"
                    (format nil "~d changed, ~d touched, ~d errors~@[: ~a~]" c0 t0 e0
                            (and (plusp (+ c0 t0 e0)) out0)))
              (loop for (name path from to want field) in
                    `(("a new comment on #2926" ,i2926 "\"comments\": 4" "\"comments\": 5" :changed "comments 4 -> 5")
                      ("#2943 closed" ,i2943 "\"state\": \"open\"" "\"state\": \"closed\"" :changed "state open -> closed")
                      ("a PR cross-referencing #2926 merged" ,t2926 "[]"
                       "[{\"event\": \"cross-referenced\", \"source\": {\"issue\": {\"number\": 3099, \"state\": \"closed\", \"pull_request\": {\"merged_at\": \"2026-12-01T00:00:00Z\"}}}}]"
                       :changed "linked - -> 3099:closed:merged")
                      ("a new commit to xslt.xml" ,src "5ad7a099838aa701b863ffe0e436fb6e3ecd7c4a" "0123456789abcdef0123456789abcdef01234567"
                       :changed "state 5ad7a099838aa701b863ffe0e436fb6e3ecd7c4a -> 0123456789abcdef0123456789abcdef01234567")
                      ("#2926's update time alone" ,i2926 "2026-10-12T13:50:12Z" "2026-11-20T09:00:00Z" :touched "updated"))
                    collect (destructuring-bind (c tc e out) (run (planted-fetcher base path from to))
                              (let ((line (find-if (lambda (l) (eql 0 (search (format nil "~:@(~a~) " want) l)))
                                                   (uiop:split-string out :separator '(#\Newline)))))
                                (list (and (zerop e)
                                           (= 1 (if (eq want :changed) c tc))
                                           (= 0 (if (eq want :changed) tc c))
                                           line (search field line) (search "re-engage" line) t)
                                      (format nil "planted: ~a is ~a" name want)
                                      (or line out))))))))))

(defun upstream-urls (text)
  "The qt4cg URLs of TEXT's Upstream regions: from each line holding
   `**Upstream**' to the next `## ' heading. github.com/qt4cg/… and
   qt4cg.org/meeting/… only, trailing punctuation dropped."
  (let ((urls '()) (inside nil))
    (dolist (line (uiop:split-string text :separator '(#\Newline)))
      (cond ((eql 0 (search "## " line)) (setf inside nil))
            ((search "**Upstream**" line) (setf inside t)))
      (when inside
        (loop for start = 0 then (1+ at)
              for at = (search "https://" line :start2 start)
              while at
              do (let* ((end (or (position-if (lambda (c) (find c " )>`\"'")) line :start at) (length line)))
                        (url (string-right-trim ".,;:" (subseq line at end))))
                   (when (or (eql 0 (search "https://github.com/qt4cg/" url))
                             (eql 0 (search "https://qt4cg.org/meeting/" url)))
                     (pushnew url urls :test #'string=))))))
    (sort urls #'string<)))

(defun drift (&key (errata (uiop:read-file-string (merge-pathnames "docs/xslt-40-draft-errata.md" *repo-root*)))
                   (threads (read-threads)))
  "The drift between threads.tsv and the errata's Upstream blocks (ERRATA, the
   file's text): a list of strings, each a URL one names and the other does
   not. NIL when they agree."
  (let ((named (upstream-urls errata))
        (listed (mapcar (lambda (r) (getf r :url)) threads)))
    (append (loop for u in named unless (member u listed :test #'string=)
                  collect (format nil "an Upstream block names ~a, which threads.tsv does not track" u))
            (loop for u in listed unless (member u named :test #'string=)
                  collect (format nil "threads.tsv tracks ~a, which no Upstream block names" u)))))

(defun drift-self-test ()
  "DRIFT proves itself: the files as they stand agree, and each planted drift
   — a URL added to an Upstream block, a row's URL dropped from every block —
   adds exactly its own finding to what the files already show, so a real
   drift reds the first row alone. A list of (OK NAME DETAIL)."
  (let* ((errata (uiop:read-file-string (merge-pathnames "docs/xslt-40-draft-errata.md" *repo-root*)))
         (threads (read-threads))
         (now (drift :errata errata :threads threads))
         (extra "https://github.com/qt4cg/qtspecs/issues/9999")
         (added (drift :errata (format nil "~a~%## 99. planted~%~%**Upstream**: ~a~%" errata extra) :threads threads))
         (dropped (drift :errata errata :threads (cons (list :url "https://github.com/qt4cg/qtspecs/issues/9998") threads))))
    (flet ((planted-row (findings marker name)
             (let ((new (set-difference findings now :test #'string=)))
               (list (and (= 1 (length new)) (search marker (first new)) t) name
                     (format nil "~{~a~^; ~}" new)))))
      (list (list (null now) "threads.tsv and the errata's Upstream blocks name the same URLs" (format nil "~{~a~^; ~}" now))
            (planted-row added extra "planted: a URL only an Upstream block names is found")
            (planted-row dropped "9998" "planted: a URL only threads.tsv tracks is found")))))

(defun main ()
  "check.sh's entry: CHECK live, exit 0 when nothing changed, 1 when a thread
   changed or was touched, 2 when a GET failed."
  (multiple-value-bind (changed touched errors) (check)
    (uiop:quit (cond ((plusp errors) 2) ((plusp (+ changed touched)) 1) (t 0)))))
