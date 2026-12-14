;;;; test/network-mock.sexp — the network mock's response table
;;;; (test/network-mock.lisp; internal record of 2026-11-27, decision of 2026-11-27). Each entry: an
;;;; http(s) URI (its fragment ignored), the corpus CASES it answers — no
;;;; entry is global (internal record of 2026-11-27 F8) — and the response: :status 200 with a
;;;; :media-type and a :body that a corpus SHIPS (:corpus, a key of
;;;; data/corpora.sexp, and the :file under its root), or :status
;;;; :unshipped with the :reason no body is given, whose cases the drivers
;;;; skip. Nothing was fetched to make this table, and nothing reads it but
;;;; the mock: every URI not here is refused by name.
(
 ;; XSLT 3.0 and 4.0 misc/error error-1160a: document('…schema-for-xslt20.xsd
 ;; #123456789'). The suites ship the schema under attr/validation/; the
 ;; xslt40-test copy is byte-identical (cmp, 2026-11-27). A copy by name,
 ;; not compared with the live document, which nothing here fetches.
 (:uri "http://www.w3.org/2005/11/schema-for-xslt20.xsd"
  :cases ("error-1160a")
  :status 200 :media-type "application/xml"
  :body (:corpus :xslt30-test :file "tests/attr/validation/schema-for-xslt20.xsd"))
 ;; Bodies no suite ships: decision of 2026-11-27 (David 2026-11-27), no capture.
 ;; Their cases stay skipped with this reason.
 (:uri "https://www.saxonica.com/welcome/welcome.xml"
  :cases ("evaluate-048")
  :status :unshipped
  :reason "a live page no suite ships; no capture (decision of 2026-11-27)")
 (:uri "https://timeanddate.com"
  :cases ("fn-unparsed-text-054a")
  :status :unshipped
  :reason "a live page no suite ships; no capture (decision of 2026-11-27)"))
