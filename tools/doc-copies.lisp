;;;; tools/doc-copies.lisp — the project's own pages as a citable source
;;;; (internal record of 2026-12-02, decision of 2026-12-02; internal record of 2026-12-02 R3, internal record of 2026-12-02's design).
;;;;
;;;; A docs/techniques/ page states a technique the code rests on, and each
;;;; of its sections carries an explicit id written above its heading
;;;; (`<a id="hash-join"></a>'), never renamed or reused (the pages' README
;;;; promises it; release-scorecard holds it). That makes the page a
;;;; document the code can cite the way it cites a specification:
;;;; spec:doc-PAGE#ID with the section's heading as the title, judged by
;;;; citation-targets' JUDGE-FRAGMENT and keyed by tools/spec-links.lisp.
;;;;
;;;; THE XML FORM. The citation layer reads its documents as XML (POINTER,
;;;; the XPath of a durable key), and a page is Markdown, so each page has a
;;;; tracked XHTML rendering, data/doc-copies/PAGE.xhtml, made HERE by a
;;;; deterministic renderer of the Markdown the pages use (headings,
;;;; paragraphs, `-' lists with indented continuation lines, code spans,
;;;; emphasis, links and autolinks): one `section' element per `a id' line,
;;;; carrying the id, holding everything to the next. Not CommonMark in
;;;; general — a page that needs more fails RENDER-PAGE's own reading
;;;; (STALE-COPIES compares), it does not render wrong silently. The
;;;; spec-links cell holds each copy equal to a fresh rendering.
;;;;
;;;; THE PUBLIC LINK of such a key is the page in the PUBLISHED tree at its
;;;; published commit (PUBLIC-BASE, data/published-engine.txt; decision
;;;; 1241), never our rendering: the host is read from
;;;; the .asd's :homepage when a link is written out, so no table holds it
;;;; (tools/home-url-scan.sh's rule).

(defpackage #:doc-copies
  (:use #:cl)
  (:export #:pages #:page-key #:key-page #:doc-key-p #:copy-path #:source-path
           #:*port* #:port-page #:published-path
           #:render-page #:write-copies #:stale-copies #:public-base #:published-commit))

(in-package #:doc-copies)

(defun root () (asdf:system-source-directory :cl-xml-vocabularies))

(defparameter +pages-directory+ "docs/techniques/"
  "Where the citable pages are: every .md there but its README (the index,
   which states no technique).")

(defun pages ()
  "The citable pages' names (`joins'), sorted: made from the directory, not
   typed, so a new page is a key on the run that adds it."
  (sort (loop for p in (uiop:directory-files (merge-pathnames +pages-directory+ (root)) "*.md")
              for name = (pathname-name p)
              unless (string-equal name "README") collect name)
        #'string<))

(defun page-key (page)
  "PAGE's citation key, `doc-PAGE' (the spelling spec-cohesion's
   *DECLARED-DOCUMENTS* gives the project's documents)."
  (format nil "doc-~A" page))

(defvar *port* nil
  "A port whose docs/techniques/ pages are keys beside this tree's, as a list
   (NAME ROOT COPIES), or NIL: the port's name (`rust'), its checkout, and a
   directory its pages' XML forms are rendered to. The page joins of it is
   the key doc-rust-joins, so one key names one page whichever of the three
   trees cites it (internal record of 2026-12-03, decision of 2026-12-02). Bound by tools/port-citations.lisp
   while a port is judged; a port's pages have no tracked copy here.")

(defun port-page (page)
  "The path of PAGE's Markdown in *PORT*, as (values PATH NAME), when PAGE is
   `PORT-NAME' and the port has that page (its index, README, is none); NIL
   for a page of this tree."
  (when *port*
    (destructuring-bind (port root copies) *port*
      (declare (ignore copies))
      (let ((prefix (format nil "~A-" port)))
        (when (and (> (length page) (length prefix)) (string= prefix page :end2 (length prefix)))
          (let* ((name (subseq page (length prefix)))
                 (path (merge-pathnames (format nil "~A~A.md" +pages-directory+ name) root)))
            (and (not (string-equal name "readme")) (probe-file path) (values path name))))))))

(defun key-page (key)
  "The page a key names — KEY a string or keyword, `doc-joins' or :DOC-JOINS,
   or a port's, `doc-rust-joins' (*PORT*) — or NIL when KEY is no page's."
  (let ((k (string-downcase (string key))))
    (and (> (length k) 4) (string= "doc-" k :end2 4)
         (or (find (subseq k 4) (pages) :test #'string=)
             (and (port-page (subseq k 4)) (subseq k 4))))))

(defun doc-key-p (key) (and (key-page key) t))

(defun published-path (page)
  "PAGE's path in the tree that publishes it, this one or *PORT*."
  (format nil "~A~A.md" +pages-directory+ (or (nth-value 1 (port-page page)) page)))

(defun source-path (page)
  "PAGE's Markdown."
  (or (port-page page) (merge-pathnames (published-path page) (root))))

(defun copy-path (page)
  "PAGE's XML form: tracked, data/doc-copies/PAGE.xhtml, for a page of this
   tree; for one of *PORT*'s, rendered now into the port's copies directory."
  (if (port-page page)
      (let ((path (merge-pathnames (format nil "~A.xhtml" page) (third *port*))))
        (write-copy page path)
        path)
      (merge-pathnames (format nil "data/doc-copies/~A.xhtml" page) (root))))

(defun escape (s &key (start 0) (end (length s)))
  "S from START to END with the ampersand, the angle brackets and the
   double quote escaped, for XML text and attributes."
  (with-output-to-string (o)
    (loop for i from start below end
          for c = (char s i)
          do (case (char-code c)
               (38 (write-string "&amp;" o))
               (60 (write-string "&lt;" o))
               (62 (write-string "&gt;" o))
               (34 (write-string "&quot;" o))
               (t (write-char c o))))))

(defun markup (s)
  "S's inline Markdown as XHTML: `code' spans (their text literal), <URL>
   autolinks, [TEXT](URL) links, **strong** and *emphasis*; everything else
   escaped text. A marker with no closer is text."
  (with-output-to-string (o)
    (let ((i 0) (n (length s)))
      (flet ((closer (marker from) (search marker s :start2 from)))
        (loop while (< i n)
              do (let ((c (char s i)))
                   (cond
                     ((and (char= c #\`) (closer "`" (1+ i)))
                      (let ((e (closer "`" (1+ i))))
                        (format o "<code>~A</code>" (escape s :start (1+ i) :end e))
                        (setf i (1+ e))))
                     ((and (char= c #\<) (< (+ i 8) n)
                           (or (string= "<http://" s :start2 i :end2 (+ i 8))
                               (and (< (+ i 9) n) (string= "<https://" s :start2 i :end2 (+ i 9))))
                           (closer ">" i))
                      (let* ((e (closer ">" i)) (url (escape s :start (1+ i) :end e)))
                        (format o "<a href=\"~A\">~A</a>" url url)
                        (setf i (1+ e))))
                     ((and (char= c #\[) (closer "](" i) (closer ")" (closer "](" i)))
                      (let* ((m (closer "](" i)) (e (closer ")" m)))
                        (format o "<a href=\"~A\">~A</a>" (escape s :start (+ m 2) :end e)
                                (markup (subseq s (1+ i) m)))
                        (setf i (1+ e))))
                     ((and (char= c #\*) (< (1+ i) n) (char= (char s (1+ i)) #\*) (closer "**" (+ i 2)))
                      (let ((e (closer "**" (+ i 2))))
                        (format o "<strong>~A</strong>" (markup (subseq s (+ i 2) e)))
                        (setf i (+ e 2))))
                     ((and (char= c #\*) (closer "*" (1+ i)))
                      (let ((e (closer "*" (1+ i))))
                        (format o "<em>~A</em>" (markup (subseq s (1+ i) e)))
                        (setf i (1+ e))))
                     (t (write-string (escape (string c)) o) (incf i)))))))))

(defun anchor-line-id (line)
  "The id of LINE when LINE is an `a id' anchor alone — the pages' section
   ids, written above a heading — else NIL."
  (let* ((s (string-trim " " line))
         (open "<a id=")
         (close "></a>"))
    (when (and (> (length s) (+ (length open) (length close) 2))
               (eql 0 (search open s))
               (eql (- (length s) (length close)) (search close s :from-end t)))
      (string-trim "'\"" (subseq s (length open) (- (length s) (length close)))))))

(defun heading-level (line)
  "N for an ATX heading of N `#'s and a space, else NIL."
  (let ((n (or (position #\# line :test-not #'char=) (length line))))
    (and (<= 1 n 6) (< n (length line)) (char= (char line n) #\Space) n)))

(defun render-page (page)
  "PAGE's XHTML form, as a string: its level-one heading the title; a
   `section' per `a id' line, carrying the id and holding everything to the
   next one; headings, paragraphs and `-' lists (an item's indented or lazy
   continuation lines joined to it) with their inline markup (MARKUP).
   Deterministic: the same page renders to the same octets."
  (let ((title nil) (body (make-string-output-stream))
        (para '()) (item '()) (in-list nil) (in-section nil))
    (labels ((joined (lines) (format nil "~{~A~^~%~}" (reverse lines)))
             (flush-para ()
               (when para
                 (format body "<p>~A</p>~%" (markup (joined para)))
                 (setf para '())))
             (flush-item ()
               (when item
                 (format body "<li>~A</li>~%" (markup (joined item)))
                 (setf item '())))
             (close-blocks ()
               (flush-para) (flush-item)
               (when in-list (format body "</ul>~%") (setf in-list nil))))
      (dolist (raw (uiop:read-file-lines (source-path page) :external-format :utf-8))
        (let* ((line (string-right-trim '(#\Space #\Tab #\Return) raw))
               (id (anchor-line-id line))
               (level (and (not id) (heading-level line))))
          (cond
            ((zerop (length line)) (close-blocks))
            (id (close-blocks)
                (when in-section (format body "</section>~%"))
                (format body "<section id=\"~A\">~%" (escape id))
                (setf in-section t))
            (level (close-blocks)
                   (let ((text (string-trim " " (subseq line level))))
                     (when (and (= level 1) (null title)) (setf title text))
                     (format body "<h~D>~A</h~D>~%" level (markup text) level)))
            ((and (>= (length line) 2) (string= "- " line :end2 2))
             (flush-para) (flush-item)
             (unless in-list (format body "<ul>~%") (setf in-list t))
             (push (subseq line 2) item))
            ((and item (>= (length line) 2) (string= "  " line :end2 2))
             (push (string-left-trim " " line) item))
            (item (push line item))
            (t (push line para)))))
      (close-blocks)
      (when in-section (format body "</section>~%")))
    (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<!-- ~A as XML, for the citation layer: spec:~A#ID names a section by its id. Rendered by tools/doc-copies.lisp (internal record of 2026-12-02); re-render it when the page changes, as the spec-links cell compares the two. -->~%<html xmlns=\"http://www.w3.org/1999/xhtml\">~%<head><title>~A</title></head>~%<body>~%~A</body>~%</html>~%"
            (published-path page) (page-key page) (escape (or title page)) (get-output-stream-string body))))

(defun write-copy (page path)
  "PAGE rendered to PATH when PATH does not hold that rendering already; true
   when it was written."
  (let ((text (render-page page)))
    (unless (and (probe-file path)
                 (string= text (uiop:read-file-string path :external-format :utf-8)))
      (ensure-directories-exist path)
      (with-open-file (o path :direction :output :if-exists :supersede
                              :external-format :utf-8)
        (write-string text o))
      t)))

(defun write-copies ()
  "Render every page to its copy (COPY-PATH), writing only a copy whose
   octets change; the pages written."
  (loop for page in (pages)
        when (write-copy page (copy-path page)) collect page))

(defun stale-copies ()
  "(PAGE WHY) for each page whose tracked copy is absent or is not a fresh
   rendering of the page, and each copy with no page — what the spec-links
   cell reds on. Empty when every copy is current."
  (let ((pages (pages)))
    (append
     (loop for page in pages
           for path = (copy-path page)
           unless (probe-file path)
             collect (list page "no copy: re-render (doc-copies:write-copies)")
           else unless (string= (render-page page)
                                (uiop:read-file-string path :external-format :utf-8))
                  collect (list page "the copy is not the page's rendering: re-render (doc-copies:write-copies)"))
     (loop for p in (uiop:directory-files (merge-pathnames "data/doc-copies/" (root)) "*.xhtml")
           unless (member (pathname-name p) pages :test #'string=)
             collect (list (pathname-name p) "a copy with no page under docs/techniques/")))))

(defun published-commit ()
  "The commit of the published tree a link names: data/published-engine.txt's
   one row (`cl-xml-vocabularies COMMIT'), recorded when a point update is
   pushed (decision of 2026-12-02). The published repository carries no release
   tag, so a link at `v' and the .asd's :version answered 404; a commit
   names the text the published tree carries, as a dated TR URL does a
   specification's. Refused when the file has no such row."
  (let* ((path (merge-pathnames "data/published-engine.txt" (root)))
         (row (find-if (lambda (line)
                         (and (plusp (length line))
                              (char/= (char line 0) #\#)
                              (uiop:string-prefix-p "cl-xml-vocabularies " line)))
                       (uiop:read-file-lines path)))
         (commit (and row (string-trim " " (subseq row (length "cl-xml-vocabularies "))))))
    (unless (and commit (= (length commit) 40)
                 (every (lambda (c) (digit-char-p c 16)) commit))
      (error "doc-copies: ~A gives no published commit for cl-xml-vocabularies" path))
    commit))

(defun public-base ()
  "The URL a page path of the published tree is resolved against: the
   .asd's :homepage (its one declared place, tools/home-url-scan.sh), the
   hosting service's path to a file at a commit (`/blob/COMMIT/', the
   layout of the service :homepage names), and PUBLISHED-COMMIT. Read when a link is
   written out, never stored: data/spec-links.sexp holds a doc row's link
   relative to the published tree's root."
  (format nil "~A/blob/~A/"
          (string-right-trim "/" (asdf:system-homepage (asdf:find-system :cl-xml-vocabularies)))
          (published-commit)))
