# Security policy — cl-xml-vocabularies

## Reporting a problem

Please report a suspected vulnerability **privately**, not in a public
issue: email the maintainer, David Hart, at `david@afluentlife.com`. Say
which commit you tested, and include the smallest stylesheet, query or
document that shows the problem and what it lets an attacker do. Reports
go to him personally; there is no security team or embargo process.

**Supported release: 0.3.0.** Security fixes are made for 0.3.0 and the
default branch. 0.2.0 and 0.1.0 are no longer supported: upgrade to 0.3.0
(its release notes list the behaviour changes to read first).

## What the engine does by default

The engine is not hardened for untrusted stylesheets, queries or
documents. The state of that work is `docs/backlog/security-hardening.xhtml`
(status: **partial**). Each statement below names the function that
enforces it; where nothing enforces a policy, it says so. What holds today:

- **Dynamic evaluation is off.** `xsl:evaluate` raises XTDE3175 (or runs its
  `xsl:fallback`) unless the host binds
  `cl-xml-vocabularies/xslt:*dynamic-evaluation-enabled*` to true, or passes
  `:enable-dynamic-evaluation t` to `transform`: `exec-evaluate` asks the
  special and calls `exec-evaluate-disabled` when it is false
  (src/xslt/instructions.lisp). An expression built from untrusted data
  would otherwise be an XPath interpreter handed to the data's author.
  Enabled, a target in an XSLT **4.0** stylesheet runs at the trust its `trusted`
  attribute gives it (spec:xslt-40#dynamic-xpath “Dynamic XPath Evaluation”, an
  AVT boolean whose default is **no**): `%evaluate-trusted-p` reads it — absent or no is
  untrusted, yes is the stylesheet's own trust, a literal outside
  yes/no/true/false/1/0 is XTSE0020 (`compile-evaluate-trusted`,
  src/xslt/compiler.lisp) and one in braces XTDE0030 — and
  `%evaluate-at-trust` runs an untrusted target as fn:transform runs
  untrusted nested code: every trust cell NIL, no xsl:evaluate inside it,
  its returned function items marked (src/xslt/instructions.lisp). A 3.0
  stylesheet has no such attribute; its target keeps the stylesheet's trust
  (internal record of 2026-11-09, decision of 2026-11-10).
- **External entities and DTDs (trust-external), closed by default.** A
  parse by the scaffold reader fetches an external DTD subset or external
  entity only when `cl-xml-vocabularies/dom:*trust-external*` is true, and
  only from the local file system: `%read-external-text` refuses a system
  identifier with any URI scheme first (it is never fetched, at any trust:
  an XHTML DOCTYPE naming an http: DTD parses as before), then, when the
  special is false, refuses before it opens anything
  (src/dom/scaffold.lisp). The special is **NIL by default** (decision of 2026-11-21,
  internal record of 2026-11-21, closing internal record of 2026-11-21's external-entity door): a parse no caller
  grants — `cl-xml-vocabularies/dom:parse-xml` of a document another party
  sent, the principal source, a stylesheet module — resolves no external
  identifier, and a reference to one, or an external subset, is
  `cl-xml-vocabularies/dom:external-resource-untrusted` (FODC0016 at the
  doors). A host GRANTS the trust by binding the special to T around the
  parse, as it grants fn:put's writes through `*trust-expath-file*`; the
  conformance harnesses do (test/qt3-driver.lisp's `run-qt3-test-set`,
  test/xslt30-driver.lisp's `run-xslt30-test-set`, tools/xmlconf.lisp's
  `run`), and the engine reads its own CLDR data at T. Under **4.0** (F&O
  4.0's `trust-external` option of fn:doc, fn:doc-available, fn:parse-xml
  and XSLT's document()), an **absent option means false**; under 3.1 it
  means the trust in force; and an inner scope can make trust stricter,
  never looser — `%with-external-trust`
  binds the special for those doors (src/fn/uri-schemes.lisp, decided
  2026-10-20). The schema walker (`walk-xsd-file`) parses with the scaffold
  reader too. Two host-called parses use cxml instead —
  `xsd:parse-to-symbol-tree` (src/xsd/symbol-tree-builder.lisp) and
  `nav:parse-file-to-stp` (the optional dom-stp system) — and give cxml
  `cl-xml-vocabularies/dom:trusted-entity-resolver`, which asks the same
  special in the same order, so they too fetch an external subset or
  entity only when the host grants it (decision of 2026-11-21, internal record of 2026-11-22; until then
  they fetched whatever the special said). **At the host's door** —
  `dom:parse-xml`, a transform's principal source (tree or streamed), the
  two cxml parses — a refusal reaches the host as `err:FODC0016 — DOOR:
  ...`, an ERROR its handler catches, the condition and message every
  engine door (fn:doc, fn:parse-xml, document(), xsl:source-document)
  raises; inside the parse, and inside an engine door that turns it into
  its own error (`dom:*engine-refusal-door*`), it stays
  `external-resource-untrusted`, a SERIOUS-CONDITION, so no
  error-to-fallback handler between swallows it.
- **No network by default.** HTTP retrieval is a separate system,
  `cl-xml-vocabularies/http`, that nothing in the default graph loads, and
  loading it registers nothing: `install` registers its handler for http:
  and https:, `uninstall` removes it (src/http/http-scheme.lisp). Once
  installed, the handler's `handle-doc` parses a fetched document with
  `*trust-external*` bound to NIL whatever the caller's door allows, so an
  external subset or entity a remote document names is refused (FODC0016
  at the door) rather than read from the local file system (internal record of 2026-11-09).
- **EXPath File is behind its own trust.** The optional
  `cl-xml-vocabularies/expath-file` system registers its functions when
  loaded, but every one calls `file-door` first, which refuses with
  FODC0016 unless `cl-xml-vocabularies/dom:*trust-expath-file*` is T or a
  directory that exists; with a directory, `resolve` refuses a path whose
  canonical form (`..` and symbolic links resolved) lies outside it
  (src/expath/file.lisp), asking `trust-admits-path-p`
  (src/dom/scaffold.lisp) — the ONE reading of a NIL / T / directory cell
  that fn:put, the read cell below and XLink share (internal record of 2026-11-09, decision of 2026-11-10).
  The default is NIL. EXPath Binary (optional,
  `cl-xml-vocabularies/expath-binary`) touches no file.
- **fn:put is behind EXPath File's trust.** With the XQuery Update Facility
  loaded (`cl-xml-vocabularies/xquery-update`), `apply-put` asks
  `cl-xml-vocabularies/dom:*trust-expath-file*` before anything is written,
  through `refuse-untrusted-path` (src/dom/scaffold.lisp), the same NIL / T /
  directory reading: NIL (the default) refuses every fn:put with FODC0016, a
  directory refuses a path outside it (src/xquery-update/eval.lisp). There
  is one write-trust cell; fn:put's own `*file-write-trust*` was retired by
  internal record of 2026-11-09.
- **XLink linkbases** are retrieved by `load-linkbases` only as
  `cl-xml-vocabularies/xlink:*linkbase-trust*` admits them —
  `%linkbase-trusted-p`: NIL (the default) refuses every retrieval, T
  admits any, a directory admits file: URIs within it by
  `trust-admits-path-p`'s reading — the whole path canonical, so a link
  inside the directory that leads out of it is refused — and no other URI,
  so no network (src/xlink/xlink.lisp; internal record of 2026-11-09, decision of 2026-11-10: until then
  only the file's directory was resolved, and a file link leading out was
  admitted).
- **The SPARQL reader** no longer evaluates input through the Lisp reader
  (fixed 2026-08-24; a guard in `test/discipline-guards.lisp` keeps it so).
- **Local file reads and result delivery are behind one cell, open by
  default.** `cl-xml-vocabularies/dom:*trust-local-files*` is T, NIL or a
  directory, in EXPath File's shape; **T is the default**, so a host that
  sets nothing reads and delivers as before. NIL refuses, and a directory
  refuses outside itself (`..` and symbolic links resolved), with FODC0016
  before the file is touched — `refuse-untrusted-file` (src/fn/uri-schemes.lisp)
  through `refuse-untrusted-path` (src/dom/scaffold.lisp) — at every
  fall-through to the file system: the file: scheme handler's `handle-doc`,
  `handle-resource` and `handle-collection`; `retrieve-resource`'s schemeless
  branch; `%archive-part-octets` and the zip collection; `%document-path`
  (fn:doc by path, `document()`, dtd-validation's re-parse);
  `stream-source-for-href` (a streamed `xsl:source-document`);
  `%fn-transform-stylesheet` (fn:transform's `stylesheet-location`, its
  read, src/xslt/fn-transform.lisp);
  `%module-reference-pathname` (`xsl:include`, `xsl:import`,
  `xsl:import-schema`); `schema-location-pathname` (XQuery's `import module`
  and `import schema` hints, fn:load-xquery-module's `location-hints`);
  `fetch-parameter-document`; SPARQL `FROM` and `LOAD`
  (`load-iri-as-triples`, src/sparql/eval/eval.lisp, which refuses before
  it probes the path; `FROM`'s loader `try-load-iri-as-graph`, which answers
  an empty graph for an IRI it cannot load, lets the refusal through, and
  `LOAD SILENT` swallows it as it swallows any failure — nothing is read;
  internal record of 2026-11-09, decision of 2026-11-10); and both result-delivery backends'
  `deliver-result-document`, which refuse before anything is buffered, so a
  refused delivery writes no result at all. The condition is
  `cl-xml-vocabularies/dom:path-untrusted`, an error whose report carries
  the code. fn:doc-available,
  fn:unparsed-text-available and fn:stream-available answer false for a
  refused reference, without probing it. The cell is asked AFTER the host's
  own answers — a `:document-resolver`, the mirror
  `cl-xml-vocabularies/fn:*uri-resource-overrides*`, the available
  documents and collections — which are the caller's allow-list. (internal record of 2026-11-09.)
- **A root directory admits no network.** Under NIL or a directory the
  optional http(s) handler retrieves nothing — `trusted-fetch` asks for T
  (src/http/http-scheme.lisp) — and XLink's directory admits only file:
  IRIs (`%linkbase-trusted-p`, above). There is no separate network cell: a
  host that sets a root and wants http(s) documents supplies them itself,
  through its `:document-resolver` or the mirror, which are asked before
  any cell (internal record of 2026-11-09, decision of 2026-11-10).
- **A file: URI names this machine or nothing.** After resolution, a file:
  URI is read only when its authority is empty or `localhost` (RFC 8089
  §2: the "file-auth" rule "can match the string "localhost" that is
  interpreted as "the machine from which the URI is being interpreted,"
  exactly as if no authority were present"); any other
  authority, and a network-path reference `//host/…`, is refused with the
  door's cannot-retrieve code — FODC0002 (fn:doc, document(), collection,
  xsl:source-document), FOUT1170 (the unparsed-text family), XTSE0165
  (xsl:include, xsl:import), FOXT0002 (fn:transform), XQST0059 (XQuery's
  module and schema imports), false from the -available functions, a fatal
  error for XInclude and `file:invalid-path` for EXPath File — before the
  file system is touched (`local-file-uri-path`, src/fn/uri-schemes.lisp).
  The authority is never looked up. On Windows a path that names a network
  location (`\\host\share`, `\\?\`, `\\.\`) is refused too, whatever
  spelled it, unless the host's `*trust-local-files*` directory admits it:
  no document-supplied URI opens a network volume.
- **Locale names stay in the engine's data.** A collation URI's `lang` and
  a `lang` given to number formatting name a file under data/cldr/; a lang
  holding `/` or `..` names no shipped data, whatever the trust, and no
  path is made from it (`%tailoring-rules-pathname`,
  src/collation/tailoring.lisp; `rbnf-locale`, src/fn/rbnf.lisp). The
  engine reads its own CLDR files at its own trust, `*trust-external*` T for
  their DTD, so number formatting works inside untrusted nested code
  (`%cldr-document-element`, src/fn/rbnf.lisp). (internal record of 2026-11-09, decision of 2026-11-10.)
- **The environment** is open: fn:environment-variable and
  fn:available-environment-variables read
  `cl-xml-vocabularies/fn::*environment-variables*`, whose default
  `:process` is this process's environment. A host denies access by
  binding it to NIL (no variables) or supplies its own alist of
  `(name . value)` strings (src/fn/context.lisp). Untrusted nested code
  (below) sees NO environment variables: XQuery 4.0's
  spec:xquery-40#id-security-resources “External Resources and Security”
  lists access to environment variables among the external-resource
  capabilities, and
  `call-with-nested-code-trust` binds the cell
  `cl-xml-vocabularies/dom:*trust-environment*` to NIL, under which both
  functions answer the empty sequence; a function item the trusted caller
  made reads the caller's environment again (internal record of 2026-11-15, decision of 2026-11-15, which
  reverses the environment half of decision of 2026-11-09 — until then untrusted code
  kept the caller's environment).

What is **open** (in the hardening note's priority order):

1. **File access, unless the host closes it.** With the default
   `*trust-local-files*` T, every reach point above reads any local file the
   process can read — `trust-external` governs only what a parsed document
   names, not the URI the code passes. A server evaluating a query it does
   not trust runs it as an untrusted evaluation,
   `(cl-xml-vocabularies/dom:call-with-nested-code-trust nil thunk)`: every
   cell NIL, so fn:doc, fn:doc-available, unparsed-text, unparsed-text-lines,
   unparsed-text-available, collection and json-doc of a file URI refuse
   (FODC0016, or false), and its parses fetch nothing (internal record of 2026-11-21 measured
   each; decision of 2026-11-21). A host's **`:document-resolver` is
   not a deny**: it is asked only by `resolve-and-parse-document` — always
   for `document()`, but for `fn:doc` only when no scheme handler answered
   first (`%doc-string` calls `dispatch-uri-doc` before it, so
   `doc('file:…')` of an existing file never reaches the resolver) — and a
   NIL answer falls through to the file system; it refuses only by
   signalling an error. `retrieve-resource` (the unparsed-text family,
   json-doc) and `fn:collection` never ask it. A host serving untrusted
   stylesheets binds `*trust-local-files*` to NIL or a directory, or
   sandboxes the process.
2. **Code loading.** Four doors load and run code from a local path the
   calling code names: `fn:transform` (`%fn-transform-stylesheet`,
   src/xslt/fn-transform.lisp) and `fn:load-xquery-module`
   (`library-module-to-load` → `find-library-module`, src/xquery/eval.lisp)
   at run time; `xsl:include` / `xsl:import` (`process-include-import`,
   src/xslt/compiler.lisp) and XQuery's `import module`
   (`library-module-truenames`) at compile time. The code is retrieved under
   the caller's trust — the read cell above. Once loaded, F&O 4.0's
   **`trusted` option** of `fn:transform` and `fn:load-xquery-module`
   decides what it may reach (`nested-code-trusted-p`,
   src/fn/uri-schemes.lisp): under 4.0 an **absent option means false**,
   and untrusted nested code runs at the strictest trust —
   `call-with-nested-code-trust` binds `*trust-local-files*`,
   `*trust-external*` and `*trust-expath-file*` to NIL
   (src/dom/scaffold.lisp), and fn:transform also turns `xsl:evaluate` off —
   including the statically referenced modules of the nested stylesheet or
   module and, for a loaded module, its functions WHENEVER the caller invokes
   them (`module-function-item` marks them, `eval-with-user-functions` runs
   them untrusted). A function item untrusted nested code hands BACK runs
   untrusted too whenever it is invoked: `mark-untrusted-function-items`
   (src/fn/uri-schemes.lisp) replaces each one in fn:transform's results —
   raw delivery's sequences, maps and arrays at any depth, the value the
   post-process function receives (`%fn-transform-mark-results`,
   src/xslt/fn-transform.lisp) — and in an untrusted loaded module's
   variables (`fn:load-xquery-module`) (internal record of 2026-11-09, decision of 2026-11-09).
   `trusted: true()` gives the caller's trust, never more:
   an inner trusted call under an untrusted outer one stays untrusted.
   Resources the caller made available (its resolver, its mirror, its
   available documents) stay available — but a document the trusted caller
   merely READ is not among them: fn:doc's execution-scope cache is keyed by
   the trust of the code that asks (`documents-by-uri-key`,
   src/fn/runtime.lisp), so untrusted code's fn:doc of it meets the door
   (internal record of 2026-11-15, decision of 2026-11-15). An untrusted module's `import module` asks the
   read cell for every module file, the host's `*module-locations*`
   included (`library-module-truenames`, src/xquery/eval.lisp; internal record of 2026-11-15,
   decision of 2026-11-15). Under 3.1, whose option tables have
   no such key, the option is not read and nested code has the caller's
   trust. `xsl:evaluate`'s own `trusted` attribute (XSLT 4.0) is read the
   same way (above); xsl:evaluate is off unless the host enables it.
3. **Result delivery, unless the host closes it.** A transform delivers
   secondary results only when asked — `:deliver-results t` to `transform`
   or `transform-prepared` (opt-in since 2026-09-16); otherwise the
   `xsl:result-document` results are returned in memory. Once asked, with
   `*trust-local-files*` T, `deliver-result-documents` writes each result
   wherever its absolutized href resolves: `commit-delivery` of the file
   backend creates the directories and supersedes the file; the zip backend
   rewrites the archive (src/xslt/result-delivery.lisp). NIL or a directory
   closes or confines it (above).
4. **XInclude** (src/xinclude/) has two doors, and only one asks trust.
   Called by a host — `resolve`, `resolve-file` — it stays a host-invoked
   processor, by decision (internal record of 2026-11-09, decision of 2026-11-10): it reads any local file
   an `xi:include` names (`resolve-href-relative-to`, `acquire`), with no
   trust check, because only a host calls it — a host that runs it over
   untrusted input confines it itself. Reached by a stylesheet or a query —
   F&O 4.0's `xinclude` option of fn:doc, fn:doc-available, fn:parse-xml
   and XSLT's document(), through `fn::*xinclude-hook*` (internal record of 2026-11-26,
   decision of 2026-11-25) — it is `fn-option-processor`, whose `acquire` asks,
   before anything is probed, the two cells every fn: door asks:
   `*trust-external*` as the door bound it (F&O 4.0's trust-external
   covers documents referenced by XInclude elements; absent means false
   under 4.0), and `*trust-local-files*` for a file (`refuse-untrusted-file`)
   — src/xinclude/fn-option.lisp. A refusal is FODC0016 at the door (false
   for fn:doc-available) and no `xi:fallback` hides it. Untrusted nested
   code has both cells NIL, so it reads no file an `xi:include` names.
   Without the XInclude system loaded the option is FODC0013
   (`%refuse-unexpanded-xinclude`, src/fn/uri-schemes.lisp);
   fn:parse-xml-fragment, which F&O 4.0 says invokes no XInclude
   processing, refuses it with FODC0013 always.
5. **Resource limits.** There is no time or output limit by default; a
   hostile stylesheet can run for as long as the host lets it. The limits
   that hold by default each refuse with an error a host's `error` handler
   catches:
   - **Entity expansion** is charged against a budget proportional to the
     input (`scaffold-scan`, src/dom/scaffold.lisp), and a DTD's parameter
     entities stop at a fixed limit (`*dtd-expansion-limit*`,
     src/dom/dtd.lisp).
   - **Document depth.** A document parsed by the engine may nest elements
     at most `cl-xml-vocabularies/dom:*document-depth-limit*` deep (2,000 by
     default) — at `dom:parse-xml`, a transform's source and stylesheet
     modules, fn:doc, fn:parse-xml, document() and xsl:source-document —
     and the same cell bounds the HTML parser's open elements and the
     nesting of the Turtle and SPARQL readers. Past it the parse is refused
     with err:XPDY0130 (`cl-xml-vocabularies/dom:implementation-limit-exceeded`).
     A host may raise the cell; it should then run the engine on a thread
     with a larger control stack.
   - **Control stack.** Should any recursion in the engine still run out of
     control stack, the engine reports it as err:XPDY0130, the same error,
     rather than as a host storage condition — in a transform, stylesheet
     compilation, result serialization, an XPath or XQuery evaluation, a
     parse, the HTML copy, the Turtle, TriG and SPARQL readers, SPARQL
     evaluation and `cl-xml-vocabularies/dom:parse-html`
     (`call-converting-stack-exhaustion`, src/dom/engine-scope.lisp). The
     conversion is made at the outermost engine scope, so an xsl:try or an
     XQuery try/catch inside the evaluation does not catch it; the host's
     `error` handler does.
   - **Attributes.** The uniqueness of a start tag's attributes and
     namespace declarations is checked in time linear in the tag.
   - **Expression nesting.** XPath expressions are refused past a fixed
     nesting (XPST0003); the XQuery and XQueryX readers refuse before their
     descent can run out of stack.
   - **Expression length.** The XPath grammar extends a long
     comma-separated sequence, path expression or predicate chain in place,
     so its parse time grows linearly with its length. A long argument list
     is not covered: its parse time still grows faster than its length.
   - **User recursion.** XQuery functions, function items, XSLT templates
     and xsl:function are refused with XPDY0130 before they exhaust the
     control stack.
   - **Materialisation.** A range or sequence materialised past a fixed
     number of items (`*materialize-limit*`, src/protocol/sequences.lisp) is
     refused with XPDY0130.
   - **Picture widths.** A width modifier in a date or time picture
     wider than `cl-xml-vocabularies/fn:*picture-width-limit*` characters
     (10,000 by default; a cell the host may raise) is refused with
     XPDY0130 before anything is padded.
   - **Numbers.** An xs:integer or xs:decimal may have at most
     `cl-xml-vocabularies/xnum:*numeric-digit-limit*` decimal digits in its
     integer part and in its fraction (100,000 by default; a cell the host
     may raise, or bind to NIL for none). A numeral past it is refused
     before it is read, and an arithmetic result past it is refused as it
     is made, each with the code its specification gives at that door:
     FOAR0002 for a literal and for arithmetic (fn:sum included), FOCA0003
     for a cast to the integer types and fn:parse-integer, FOCA0001 and
     FOCA0006 for a cast to xs:decimal (integer part, fraction), FODT0001
     and FODT0002 for a year, a duration field or a fraction of a second,
     and XPDY0130 for a numeral read as xs:double or xs:float.
   - **Regular expressions.** An XPath regular expression (and so XQuery's,
     XSLT's and SPARQL's `REGEX`) longer than
     `cl-xml-vocabularies/fn:*regex-pattern-length-limit*` characters
     (10,000 by default), or holding more than
     `cl-xml-vocabularies/fn:*regex-capture-group-limit*` capturing groups
     (1,000 by default), is refused with XPDY0130 before it is compiled;
     either cell may be raised, or bound to NIL for none. Groups are counted
     on the pattern's text, so under the `x` flag the count can be higher
     than the real groups; under the `q` flag nothing is a group. XSD
     `pattern` facets are compiled by heddle directly and do not pass
     through these two caps. heddle compiles every pattern: its
     backtracker stops at a step limit (XPDY0130), and it refuses a pattern
     that unrolls past a fixed number of automaton states (FORX0002).

   A host that runs code it does not trust can also arm an evaluation quota,
   `cl-xml-vocabularies/dom:with-evaluation-quota` (steps, a deadline,
   memory, stack), which signals `cl-xml-vocabularies/dom:quota-exceeded`
   (XPDY0130) — an `error`, so a host's handler on `error` sees it; no
   xsl:try or XQuery try/catch inside the evaluation catches it, and an
   evaluation whose quota was reached never returns a value, even if a
   handler inside it swallowed the refusal. SPARQL evaluation runs under
   the quota too: a hash join, and `VALUES`, ask the memory ledger for
   their rows before building them, and a join the ledger cannot cover is
   refused (`quota-memory`) with nothing built. Under a quota, the output a
   character map's replacements would produce is charged to the ledger
   before it is written. Until 0.3.0 `quota-exceeded` was a
   `serious-condition` that was not an `error`: a host whose `handler-case`
   or `handler-bind` on `error` should tell quota refusals apart puts a
   `quota-exceeded` clause before its `error` clause. Further hardening is
   ongoing.
6. **The transform-untrusted profile.** A host that runs a stylesheet, a
   query or an expression it does not trust, over documents it does not
   trust, can wrap the call in one form:

   ```lisp
   (cl-xml-vocabularies/fn:with-transform-untrusted-profile ()
     (transform ...))
   ```

   (or `call-with-transform-untrusted-profile` with a function). Inside it
   `*trust-local-files*` is NIL (no local file read, no result delivered:
   FODC0016), `*trust-expath-file*`, `*trust-external*` and
   `*trust-environment*` are NIL (no environment variable is readable),
   xsl:evaluate is disabled (XTDE3175, unless the host passes
   `:enable-dynamic-evaluation` to a transform inside), an evaluation
   quota is armed (30 seconds of wall time and a 1 GB ledger by default,
   unless the host has armed one), the document depth, the picture width
   and the numeric digit limits are held at their defaults or the host's
   tighter values, and a parsed document may add at most 1,000 namespace
   names and 10,000 names new to the image (XPDY0130 past either). Each
   limit is a keyword: `:trust-local-files` (NIL, or a directory to
   admit), `:quota` (`make-evaluation-quota`'s keys, or NIL),
   `:document-depth-limit`, `:picture-width-limit`,
   `:numeric-digit-limit`, `:document-new-namespace-limit`,
   `:document-new-name-limit`. The regular-expression caps (item 5) hold
   inside the profile as outside it. The profile is opt-in: it binds cells
   for the extent of the call and changes no default outside it, and it
   never loosens a cell the host has already tightened.

## On Windows

The rules above hold on Windows as on Linux and macOS; these are the
points where Windows differs ([`WINDOWS-INSTALL.md`](WINDOWS-INSTALL.md)
is the install).

- **A network path is refused** (`\\host\share`, `\\?\`, `\\.\`), however
  it was written, unless the host's `*trust-local-files*` directory admits
  it (item "A file: URI names this machine or nothing", above).
- **Symbolic links.** SBCL for Windows has no `SB-POSIX:SYMLINK`, so
  `HOST:SYMLINK` signals a named refusal there instead of making a link.
- **Environment variables are matched by their exact name**, as on other
  systems, although Windows' own lookup ignores case: Windows lists the
  search path as `Path`, so `fn:environment-variable('PATH')` is the empty
  sequence there.
- **The time-zone pack** that Windows reads in place of a system
  time-zone database is pinned by digest in `data/tz-pack.sexp`, and
  `tz-pack:verify` (`tools/tz-pack.lisp`) checks an installed pack against
  it.
- **OpenSSL is not shipped.** The systems that load `cl+ssl` need OpenSSL's
  DLLs, which the user supplies: their provenance and their updates are
  the user's responsibility.

## Outside this policy

The network stack (`cl-xml-vocabularies/net-quic`, `net-quic-endpoint`,
`net-http`, `net-http2`, `net-http2-server`, `net-http3`) is experimental
and outside this policy: nothing in the engine loads it, and it is not yet
hardened or reviewed as the engine is. The transition systems
`cl-selvedge-*` and `selvedge-*` only load it under its old names.
