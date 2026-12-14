;;;; data/corpora.sexp — DRAFT (play/corpus-service, 2026-09-30).
;;;;
;;;; The externally-owned test corpora as a SERVICE: each entry names an
;;;; upstream, an exact commit, and the steps that turn that commit's tree
;;;; into the file set the suites read. A machine fills a read-only cache
;;;; from this on first use (a GitHub tarball of COMMIT, or `git archive`
;;;; of a local clone — the same bytes); nothing is synced by hand.
;;;;
;;;; :FILL steps are part of the corpus's identity, not housekeeping:
;;;; scaffold-differential and c14n-parity sample every 12th **/*.xml
;;;; under xslt30-test (limit 200), so one extra file shifts which 200 they
;;;; run and moves the gate total (tools/spec-prose.lisp *SPEC-DIRECTORY*,
;;;; measured 2026-08-29). Verified 2026-09-30: `git archive COMMIT` + these
;;;; steps reproduces each current checkout exactly — same paths, same
;;;; bytes — and WITHOUT the steps qt3tests differs by 29,048 files and
;;;; xslt30-test by 4 (the controls).
;;;;
;;;; :REQUIRED mirrors verify-everything's +REQUIRED-CORPORA+ (measured
;;;; membership); the others are referenced but no gate suite needs them.

((:name :qt3tests
  :path "test/qt3tests"
  :upstream "https://github.com/w3c/qt3tests"
  :commit "83993587711dbd5c18ed846385ec37d079d6e492"   ; 2025-12-18
  :required t
  :files 30499
  :digest "789e8982bb4fa82114ccac86d8130b0a5e3552746bc6c2efdeab7f354ca787b0"
  ;; xqueryx-tests, the context/scope differentials and *QT3-XQUERYX-ROOT*
  ;; read the EXTRACTED tree; the archive ships it zipped.
  :fill ((:unzip "xqueryx.zip") (:delete "xqueryx.zip")))

 (:name :xslt30-test
  :path "test/xslt30-test"
  :upstream "https://github.com/w3c/xslt30-test"
  :commit "6f8fd9e966ae74a251a2604abef9d904c7bc5c9b"   ; 2026-03-05
  :required t
  :files 12881
  :digest "6c7da0da00a11f73387106cfb1219b1292e0d25cafd5270cb9df0aef36b0e50a"
  ;; Moved to the project's own specs/ 2026-08-29: reference documents,
  ;; not test data, and present here they are SAMPLED (see header).
  :fill ((:delete "specs/functions-and-operators-rec20.xml")
         (:delete "specs/functions-and-operators-rec30.xml")
         (:delete "specs/xslt-lcwd30.xml")
         (:delete "specs/xslt-rec20.xml")))

 (:name :rdf-tests
  :path "test/rdf-tests"
  :upstream "https://github.com/w3c/rdf-tests"
  :commit "f84b940cf147e3b2114853ca9c0ff7e0a6d57266"   ; 2026-05-06
  :required t
  :files 4543
  :digest "352bcf60d77f2d8d9a5050b94f76cb4fe71e58ebd71f45c231c20e3d8bad6602"
  ;; Its manifests already name tests by https://w3c.github.io/rdf-tests/
  ;; IRIs; rdf-suite's IRI-TO-PATH maps them onto this root. That mapping
  ;; is this whole design in miniature.
  :fill ())

 (:name :xt-speedo
  :path "test/XT-Speedo"
  :upstream "https://github.com/Saxonica/XT-Speedo"
  :commit "5465a7488c98c6e9aedc450f9cab8b776e9f7951"   ; 2025-10-16
  :required t
  :files 2666
  :digest "68ef6059665c41aa4b5ba0e4a17b7abc3551cb439e1e6019213f1fdc4e93de7e"
  :fill ())

 (:name :qt4tests
  :path "test/qt4tests"
  :upstream "https://github.com/qt4cg/qt4tests"
  :commit "696367099f248f0c66727f6b50a6e66fcf64bd6d"   ; 2026-11-13 (internal record of 2026-11-15, decision of 2026-11-09; was c459fa05, 2026-08-19)
  :required t   ; 2026-10-15 (DQ6): qt4-gate and the xqueryx-tests 4.0-gate cells read it
  :files 4744
  :digest "ece8442a3d7c1adc92cf0d0b06e74ec17e7b881cbafcff7e4522222b5daab918"
  :fill ())

 (:name :xslt40-test
  :path "test/xslt40-test"
  :upstream "https://github.com/qt4cg/xslt40-test"
  :commit "6e8fd81c3f85b2f0167d3e32eab649ee08e707f3"   ; 2026-08-05
  :required t   ; 2026-10-16 (afl-fd FD1): xslt40-gate joined :include-qt3
  :files 13532
  :digest "d3bf5bc1a654a303b0431586cab7fbac89cce7bf61df9b201260bc118c6d61fb"
  :fill ())

 (:name :xspec
  :path "test/xspec"
  :upstream "https://github.com/xspec/xspec"
  :commit "6309b9ca89a0974371bfb2e6011a31b3824eaf34"   ; 2026-08-18
  :required nil
  :files 2290
  :digest "cd8c70109dfdaf4a6b924f6d5432eb7a80a391bda73636d71ad90400bc55d1ed"
  ;; The local checkout carries 9 more files (test/xspec/*-compiled.xq,
  ;; tutorial/xspec/*-result.html …): XSpec runs WRITE their outputs next
  ;; to the tests. A read-only cache will refuse that — redirect XSpec's
  ;; output directory before serving this one.
  :fill ())

 ;; IANA tzdata (Cloud1 TZ2, 2026-10-19): the time-zone database
 ;; fn:civil-timezone answers from when neither an override nor the system
 ;; zoneinfo does (src/eval/tz.lisp). eggert/tz is the IANA tz repository's
 ;; GitHub mirror; :COMMIT is release 2026e's tag. The data files are in
 ;; the PUBLIC DOMAIN (its LICENSE: `Unless specified below, all files in
 ;; the tz code and data (including this LICENSE file) are in the public
 ;; domain'; the exceptions named are date.c, newstrftime.3 and strftime.c,
 ;; code this engine does not read). :RELEASE is the
 ;; version the engine reports as this source's (TZ3): the repository
 ;; carries no `version' file (`make' writes one), so it is recorded here,
 ;; beside the commit it names. Not a test corpus: no gate suite needs it,
 ;; and the engine reads it only when it has been filled.
 (:name :tzdata
  :path "test/tzdata"
  :upstream "https://github.com/eggert/tz"
  :commit "039ef27cc5f062a2055cb67435d6d71adbefd27d"   ; tag 2026e, 2026-09-29
  :release "2026e"
  :license "public domain"
  :required nil
  :files 54
  :digest "dfdba0620db6cb7171b0b85c65344091028cf49eeae307df66755c08607df2a7"
  :fill ())

 ;; The W3C XML Conformance Test Suite (the x86-64 Linux machine X11 queue, 2026-10-15): XML 1.0
 ;; 2e-5e, XML 1.1 1e-2e, Namespaces in XML 1.0 1e-3e and 1.1 1e-2e. Published
 ;; as a dated release file, not a repository, so it is a :URL corpus — its
 ;; SHA-256 is checked before it is unpacked (tools/corpus-cache.lisp), and
 ;; :COMMIT is the release name. Page https://www.w3.org/XML/Test/ states no
 ;; licence of its own; the catalogs carry their contributors' notices (Sun
 ;; 1998, OASIS 1999/2001, IBM 2000/2003, University of Edinburgh / Richard
 ;; Tobin 2003-2008). Retrieved 2026-10-15; Last-Modified 2013-09-23.
 (:name :xmlts
  :path "test/xmlts"
  :url "https://www.w3.org/XML/Test/xmlts20130923.tar.gz"
  :sha256 "9b61db9f5dbffa545f4b8d78422167083a8568c59bd1129f94138f936cf6fc1f"
  :commit "20130923"
  :required nil
  :files 3386
  :digest "c40ee0d770f0e4821df5c225cc22c33fb5e4395584da422969fd27e16a9cc789"
  :fill ())

 ;; The W3C XForms 1.1 Test Suite, Edition 1 (XForms Q5, 2026-10-15): 460
 ;; XHTML cases judged by a person, plus the driver pages and per-chapter
 ;; results files. xforms/data/xforms11-model-cases.xml states the
 ;; model-level chapters (4, 6, 7, 10) as machine checks and names each case
 ;; by its path here; xforms/tools/xforms11-runner.lisp reads both. A :URL
 ;; corpus (a .zip). Served Last-Modified 2 Nov 2011, 544,185 bytes; no
 ;; licence file in the zip, so it is cached, never redistributed. Retrieved
 ;; 2026-10-15. OPTIONAL: no engine suite reads it.
 (:name :xforms11-tests
  :path "test/xforms11-tests"
  :url "https://www.w3.org/MarkUp/Forms/Test/XForms1.1/Edition1/zip/TestCases11.zip"
  :sha256 "c577ad19645f7b664a4c9ac9eace96646c4169ec33040d26c5522ed27805024b"
  :commit "TestCases11"
  :required nil
  :files 567
  :digest "9d200953d314144ded03fc078a869ab31713bf2164fe091b0def46bf15276b27"
  :fill ())

 ;; The BLAKE3 team's reference repository, for its official test vectors
 ;; (Cloud2 B3, 2026-10-19): test_vectors/test_vectors.json, last changed in
 ;; ae3e8e6 (2020-09-29), drives both of this engine's BLAKE3
 ;; implementations in the hash, keyed_hash and derive_key modes
 ;; (test/xqueryx-tests.lisp, the B3 suites). Licensed CC0-1.0 OR Apache-2.0 OR Apache-2.0
 ;; WITH LLVM-exception (LICENSE_CC0, LICENSE_A2, LICENSE_A2LLVM). Only the
 ;; JSON is read; the code in the tree is never built or run. OPTIONAL: the
 ;; BLAKE3 suite skips, saying so, when the corpus is not filled.
 (:name :blake3
  :path "test/blake3"
  :upstream "https://github.com/BLAKE3-team/BLAKE3"
  :commit "f55849f89cd85083c1c9daa2c5de20766f309c00"   ; 2026-10-01
  :required nil
  :files 105
  :digest "e7e62b3f3f9368496342d13b77c3ba452b3195bae1c2e7f4e2d53217dd78cd9f"
  :fill ())

 ;; The W3C XML Schema test suite (the x86-64 Linux machine K-F queue KF3, 2026-10-20): its
 ;; identity-constraint instance tests (ibmMeta identityConstraint and
 ;; xpathDefaultNSonKeyKeyRefUnique, msMeta IdentityConstraint_w3c, sunMeta
 ;; IdConstrDefs, 268 cases) are the corpus of tools/ic-stream-differential.lisp,
 ;; which reads them through CORPUS-ROOT and says so when they are not filled.
 ;; 00COPYRIGHT: `Copyright (C) World Wide Web Consortium 2006, 2007', `made
 ;; available under the terms of the W3C DOCUMENT NOTICE AND LICENSE'
 ;; (http://www.w3.org/Consortium/Legal/copyright-documents-19990405.html).
 ;; Cached, never redistributed. OPTIONAL: no gate suite reads it.
 (:name :xsdtests
  :path "test/xsdtests"
  :upstream "https://github.com/w3c/xsdtests"
  :commit "7bc3365c652a322f3d762021b3879eb92dae7e30"   ; 2026-04-01
  :license "W3C Document Notice and License (00COPYRIGHT)"
  :required nil
  :files 42270
  :digest "715afa5d4710395ad38d8ed56f22c1e9fc781d4fbe9689e6aade9b0b6f043420"
  :fill ()))
