;;;; test/resource-mirror/manifest.sexp — the harness's offline copy of
;;;; the web. Each entry maps a URI a test case retrieves onto a local
;;;; file, with what the TRANSPORT said when the copy was fetched: its
;;;; media type and charset, which F&O 3.1 §14.6.1 makes the first
;;;; source of an unparsed-text resource's encoding ("external encoding
;;;; information").
;;;;
;;;; Fetched ONCE, 2026-09-27 02:34 UTC, with `curl -sSL -D headers',
;;;; on the user's approval (narrative/shared-resolver-2026-09). The
;;;; catalog declares these under http:// (fn/unparsed-text's and
;;;; fn/document's environments); unparsed-text-2002 calls them as
;;;; https://, so both spellings are listed and share one copy.
;;;;
;;;; Read by test/xslt30-driver.lisp (CASE-MIRROR-OVERRIDES) into
;;;; cl-xml-vocabularies/fn:*uri-resource-overrides* for each case that
;;;; names a body here — by an environment's <resource file=…> or an
;;;; <available_documents> dependency; every case until internal record of 2026-11-27 R8 —
;;;; nothing in the gate touches the network.
(
 (:uri "http://www.w3.org/Consortium/mission.html"
  :file "w3c-consortium-mission.html"
  :media-type "text/html" :charset "UTF-8"
  :fetched-as "https://www.w3.org/Consortium/mission.html"
  :final "https://www.w3.org/mission/" :status "301 then 200"
  :fetched "2026-09-27T02:34:30Z")
 (:uri "https://www.w3.org/Consortium/mission.html"
  :file "w3c-consortium-mission.html"
  :media-type "text/html" :charset "UTF-8"
  :fetched-as "https://www.w3.org/Consortium/mission.html"
  :final "https://www.w3.org/mission/" :status "301 then 200"
  :fetched "2026-09-27T02:34:30Z")
 (:uri "http://www.w3.org/TR/1999/WD-font-19990902"
  :file "w3c-tr-1999-WD-font-19990902.html"
  :media-type "text/html" :charset "iso-8859-1"
  :fetched-as "https://www.w3.org/TR/1999/WD-font-19990902"
  :final "https://www.w3.org/TR/1999/WD-font-19990902" :status "200"
  :last-modified "2017-10-02T11:00:28Z" :fetched "2026-09-27T02:34:31Z")
 (:uri "https://www.w3.org/TR/1999/WD-font-19990902"
  :file "w3c-tr-1999-WD-font-19990902.html"
  :media-type "text/html" :charset "iso-8859-1"
  :fetched-as "https://www.w3.org/TR/1999/WD-font-19990902"
  :final "https://www.w3.org/TR/1999/WD-font-19990902" :status "200"
  :last-modified "2017-10-02T11:00:28Z" :fetched "2026-09-27T02:34:31Z")
)
