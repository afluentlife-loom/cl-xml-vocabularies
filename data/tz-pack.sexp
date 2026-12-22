;;;; data/tz-pack.sexp — the PIN of the compiled time-zone pack (internal record of 2026-12-16;
;;;; David, 2026-12-16: "Time zones: a pinned compiled tz pack").
;;;;
;;;; The pack is the pinned IANA tzdata release (data/corpora.sexp :TZDATA:
;;;; eggert/tz at the commit below, its digest checked in the corpus cache —
;;;; nothing fetched to make it) compiled by zic into TZif files,
;;;; tzdata-RELEASE/ with +VERSION, by tools/tz-pack.lisp BUILD. Installed in
;;;; *TIMEZONE-PACK-DIRECTORY* (src/eval/tz.lisp: CL_XML_VOCABULARIES_TZ_PACKS,
;;;; else $XDG_DATA_HOME/cl-xml-vocabularies/tz/, on Windows
;;;; %LOCALAPPDATA%\cl-xml-vocabularies\tz\) it is the engine's :PACK
;;;; time-zone source: after the system zoneinfo, before the text source. On
;;;; Windows, which has no zoneinfo, it is the source that answers.
;;;;
;;;; :DIGEST is TZ-PACK:TREE-DIGEST of the pack without its PACK manifest:
;;;; the SHA-256 of `RELATIVE-PATH SHA-256' lines, one per file, sorted.
;;;; TZ-PACK:VERIFY checks an installed pack against it. A new release, or
;;;; another compiler, is a new pin, written here with the commit that
;;;; changes data/corpora.sexp's :TZDATA.
(:release "2026e"
 :source-commit "039ef27cc5f062a2055cb67435d6d71adbefd27d"
 :source-digest "dfdba0620db6cb7171b0b85c65344091028cf49eeae307df66755c08607df2a7"
 :sources ("africa" "antarctica" "asia" "australasia" "etcetera" "europe"
           "factory" "northamerica" "southamerica" "backward")
 :compiler "zic (Ubuntu GLIBC 2.39-0ubuntu8.13) 2.39"
 :options ("-b" "fat")
 :files 599
 :digest "17702858c5f852de345a87d871c06939211b6ed99aac13d62786538d5a4b2e80")
