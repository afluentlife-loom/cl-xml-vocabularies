# Using cl-xml-vocabularies

How to transform, parse and run the command line, once the engine is
installed as [README.md](../README.md#install) says. Every example here
runs as written at an SBCL prompt after
`(ql:quickload :cl-xml-vocabularies/impl)`, in order in one session (the
third uses the second's `*sheet-string*`).

## Strings in, string out

```lisp
(cl-xml-vocabularies/xslt:transform-string
  "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'>
     <xsl:template match='/'><out><xsl:value-of select='count(//i)'/></out></xsl:template>
   </xsl:stylesheet>"
  "<d><i/><i/></d>")
;; => "<?xml version=\"1.0\" encoding=\"UTF-8\"?><out>2</out>"
```

## Parse once, transform many

Sources are navigator-polymorphic: an STP tree, an FXML DOM or a slice
scaffold all work.

```lisp
(defparameter *sheet-string*
  "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'>
     <xsl:template match='/'><out><xsl:value-of select='count(//i)'/></out></xsl:template>
   </xsl:stylesheet>")

(let ((sheet  (cl-xml-vocabularies/dom:parse-xml *sheet-string*))
      (source (cl-xml-vocabularies/dom:parse-xml "<d><i/><i/></d>")))
  (cl-xml-vocabularies/xslt:transform-to-string sheet source))
;; => "<?xml version=\"1.0\" encoding=\"UTF-8\"?><out>2</out>"
```

## Large documents

The slice scaffold parses a file in one pass over its octets; it has been
checked node for node against cxml-stp over the W3C test tree. With a
scaffold source and the piece sink, `xsl:copy-of` of a source subtree
copies no content bytes.

```lisp
(with-open-file (o "big.xml" :direction :output :if-exists :supersede)
  (write-string "<d><i/><i/></d>" o))

(let ((sheet  (cl-xml-vocabularies/dom:parse-xml *sheet-string*))
      (source (cl-xml-vocabularies/dom:scaffold-parse #p"big.xml")))
  (cl-xml-vocabularies/xslt:transform-to-string sheet source :result-sink :pieces))
;; => "<?xml version=\"1.0\" encoding=\"UTF-8\"?><out>2</out>"
```

## The transform's keyword arguments

`transform` and `transform-to-string` take:

- `:parameters` — an alist of `("name" . value)` for top-level `xsl:param`.
- `:base-uri` — what `document()` and `fn:doc` resolve relative URIs
  against.
- `:document-resolver` — a function from a URI to a document or `nil`,
  consulted first by `fn:doc`.
- `:initial-template` / `:initial-mode` — the XSLT 3.0 entry points.
- `:result-sink` — `:tree` (cxml-stp) or `:pieces` (the piece table). The
  output is byte-identical either way (`tools/piece-differential.lisp`
  checks it), so the choice is a cost profile, not a semantic one.
  `transform` alone also takes a sink you made, such as `make-octet-sink`'s
  over a stream ([README's streams example](../README.md#examples)).
- `:validation` (on `transform`) — `:strict` or `:lax` validates the
  principal result against the stylesheet's imported schemas, with the codes
  XSLT 3.0 §25.4.2 Validating Document Nodes gives (`XTTE1510`, `XTTE1512`,
  `XTTE1515`, and `XTTE1555` for a duplicate ID alone); `:preserve` and
  `:strip` (the default) validate nothing, and nor does any option when the
  result is raw (the json method's items, `:finish :sequence`), as
  XSLT 3.0 §25.1 Creating Secondary Results says of a result with no sequence
  normalization. On a sink you made the result is
  held whole until its verdict: a valid result then leaves exactly as it
  would unvalidated, an invalid one leaves nothing, so a consumer never
  receives part of a result that fails. That costs the whole result in
  memory, so a streamed transformation is no longer bounded when you ask for
  it. A sink that can neither hold its output (`sink-checkpoint` answers
  `nil`) nor keep it all in the process (`sink-reversible-p`) is refused
  before the transformation runs, with the code
  `Q{urn:cl-xml-vocabularies:transform}VALIDATION-UNHELD`, this engine's own
  (an `xslt-error`; `error-code-name` reads the code).
- `:enable-dynamic-evaluation` (on `transform`) — `xsl:evaluate` is off unless this is true
  ([SECURITY.md](../SECURITY.md)).
- `:on-result-complete` (on `transform` and `transform-prepared`) — a
  function of one `result-document-completed`, called as each result
  document is finished ([below](#what-a-consumer-of-a-result-is-told)).
- `:progress` (on `transform`) — `(every function)`: `function` is called
  as a `:streamed-source` is read ([below](#what-a-consumer-of-a-result-is-told)).

## What a consumer of a result is told

A result is only ever added to. The engine writes in document order, and
what an `xsl:try` might still undo (XSLT 3.0 §8.3.1 Recovery of Result
Trees), or a streamed validation might still reject, is held back until it
is decided. So nothing a sink or a stream has received is ever taken back.

That has a limit: if the run fails after output has left, what left stays.
This happens on an uncaught error, `rollback-output="no"` (XTDE3530), or a
validation error after valid records were written. The error is then the
only sign that what you hold is the start of a failed result. With
`:deliver-results`, the files are written one after another at the end, so
a failure part way leaves the files written before it.

What you can be told, as it happens:

- **The structure.** A sink you make receives the sink protocol's events
  (element start and end, attribute, namespace, text, comment, processing
  instruction, item) as they are released. `walk-result-events` gives a
  finished tree as the same events, each element with the namespace
  bindings it introduces.
- **A result document is complete.** `:on-result-complete` is called with a
  `result-document-completed` for each one: each secondary result the
  moment its `xsl:result-document` closes it, and the principal last, after
  its last octet. Read it with `result-completed-href` (`""` for the
  principal), `-output` (the `format=` name), `-method`, `-events` and
  `-octets` (on an octet sink). A secondary result finished inside an
  `xsl:try` whose error is then caught stays complete.
- **Progress.** `:progress (list 10000 fn)` calls `fn` with `:nodes` (the
  source's nodes read), `:octets` (what an octet sink has written) and
  `:final`, every 10,000 nodes and once at the end. Both counts only grow.
  Without `:progress`, nothing is counted.

```lisp
(cl-xml-vocabularies/xslt:transform
 (cl-xml-vocabularies/dom:parse-xml
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>
     <xsl:template match='/'><main/>
       <xsl:result-document href='side.xml'><side/></xsl:result-document>
     </xsl:template></xsl:stylesheet>")
 (cl-xml-vocabularies/dom:parse-xml "<d/>")
 :on-result-complete
 (lambda (c)
   (format t "~&complete: ~s~%" (cl-xml-vocabularies/xslt:result-completed-href c))))
;; prints complete: "side.xml", then complete: ""
```

## From a shell

`tools/build-cli.sh` saves the engine as `bin/cl-xslt`, whose flags follow
Saxon's: `-xsl:FILE` the stylesheet, `-s:FILE` the source (`-` for
standard input), `-o:FILE` the output, `-it:NAME` start at a named
template, `-im:NAME` apply templates in a named mode. `bin/cl-xslt --help`
lists the rest, and README's [CLI](../README.md#cli) section has a run
from an empty directory.

## Conformance notices

Some causes of a wrong answer are known, and are said where a run meets them.
Nothing is collected unless you ask:

```lisp
(let ((sheet  (cl-xml-vocabularies/dom:parse-xml *sheet-string*))
      (source (cl-xml-vocabularies/dom:parse-xml "<d><i/><i/></d>")))
  (cl-xml-vocabularies/dom:call-collecting-conformance-notices
   (lambda () (cl-xml-vocabularies/xslt:transform-to-string sheet source))
   :location "book.xsl"))
```

Its first value is a list of `conformance-notice` conditions, one for each cause
the run met, and the function's own values follow. Each has a cause, the section
the engine departs from, the module you named and what the engine does
(`conformance-notice-cause`, `-spec`, `-location`, `-what`). It does not name the
instruction. A notice never changes a value.

A notice is a `warning`, and it is signalled when it is met, so a handler can
drop it with `muffle-warning`. With `:strict t` a notice is an error in place of
the values: `nonconforming-result`, which prints the code
`Q{urn:cl-xml-vocabularies:conformance}NONCONFORMING`. XPath and XQuery calls
can be collected in the same way.
