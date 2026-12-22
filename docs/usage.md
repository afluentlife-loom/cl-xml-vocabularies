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
copies no content bytes. How much memory a parsed document and a query take,
and the tree's size limits, are in
[Performance considerations](performance.md#performance-considerations).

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
- `:result-sink` — `:pieces` (the piece table, the default) or a sink you
  made, such as `make-octet-sink`'s over a stream
  ([README's streams example](../README.md#examples)). Anything else is
  refused before the transform runs, with a sentence naming these. `:tree`
  (a cxml-stp result tree) was retired by internal record of 2026-12-06: for an STP tree, copy
  the piece result out with `piece-materialize-stp`
  (`cl-xml-vocabularies/dom-stp`).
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

## Libraries for `xsl:use-package`

A package that a stylesheet names in `xsl:use-package` is found in
`*package-library*`. `register-package` files a compiled package there,
under the name and version its `xsl:package` element declares, or under a
name and version you pass:

```lisp
(let ((cl-xml-vocabularies/xslt:*package-library* (make-hash-table :test 'equal))
      (parse (lambda (text) (cl-xml-vocabularies/dom:parse-xml text))))
  (cl-xml-vocabularies/xslt:register-package
    (cl-xml-vocabularies/xslt:compile-stylesheet
      (funcall parse
        "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'
                         xmlns:p='urn:p'>
           <xsl:function name='p:shown' visibility='public'><xsl:sequence select='1'/></xsl:function>
           <xsl:function name='p:kept'><xsl:sequence select='2'/></xsl:function>
         </xsl:stylesheet>"))
    "urn:p" "1.0.0")
  (cl-xml-vocabularies/xslt:transform-to-string
    (funcall parse
      "<xsl:package xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'
                    name='urn:main' package-version='1.0.0' xmlns:p='urn:p'
                    exclude-result-prefixes='p'>
         <xsl:use-package name='urn:p' package-version='1.0.0'/>
         <xsl:template name='main' visibility='public'><out><xsl:value-of select='p:shown()'/></out></xsl:template>
       </xsl:package>")
    nil :initial-template "main"))
;; => "<?xml version=\"1.0\" encoding=\"UTF-8\"?><out>1</out>"
```

The standard lets only an `xsl:package` be used this way. A plain
`xsl:stylesheet` is an unnamed package that "can only be used as the “top
level” of an application" (XSLT 3.0 §3.5 Packages). This engine lets you
register one under a name all the same, and then treats it as that
section's expansion of a stylesheet into a package does. A package that
uses it sees only:

- its functions, global variables and attribute sets declared
  `visibility="public"` or `"final"`;
- its named templates and modes;
- its `xsl:param`s.

A function, variable or attribute set with no `visibility` attribute stays
private to the stylesheet. Above, `p:shown()` is visible to `urn:main`.
Calling `p:kept()` there instead fails to compile with `XPST0017`, as a
call to a function that does not exist would. Declare `visibility="public"`
on whatever a library stylesheet is meant to share.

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

## What an `xsl:try` catches

An `xsl:try` catches a dynamic error raised while its content runs, with
one exception: a variable's error belongs to the try/catch context where
the variable is declared, wherever it is first read. A global variable's
error is never caught by an `xsl:try`, and the lazily evaluated local of
an `xsl:function` is caught only by a try that was running where it was
declared. XSLT 3.0 §8.3 Try/Catch: "any expression that is so rearranged
must carry its try/catch context with it".

A function item can carry such a local out of the `xsl:try` it was
declared in. The local is evaluated only when the item is called. If it
is called inside another `xsl:try` that was already running when the
local was declared (the caller's try, around the call that made the
item), that try catches the local's error. The try the local was
declared in has ended and catches nothing. With no try around the call,
the error escapes. Evaluating the local where it is declared would have
let the inner try's `xsl:catch` answer instead.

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

## Choosing a reading

Where the specification's text, the W3C test suites and other processors
part, the engine takes one reading by default and lets you choose another.
A choice is a **reading profile**: a bundle, `:default`, `:strict-text`
(the text's reading at every switch) or `:suite-compatible`, and any
switches you name over it. Give it as `:readings` to `transform`,
`compile-stylesheet`, `transform-prepared` or `evaluate-xquery`, or wrap any
call in `cl-xml-vocabularies/dom:with-readings`. A stylesheet keeps the
readings it was compiled under: running it under others is refused.

One switch, `:lower-arity-coercion`, decides XPath 4.0's function coercion
when a function of **lower** arity than the expected function type is
supplied. By default (`:expected-signature`) the coerced function takes the
expected signature, so it is accepted, as the specification's example
does. `:letter`, the strict reading (and the `:strict-text` bundle's),
compares the supplied function's own parameter and result types with the
expected ones, and refuses it when they are disjoint:

```lisp
(cl-xml-vocabularies/xquery:evaluate-xquery
 "xquery version '4.0'; replace('abc', 'b', upper-case#1)")
;; => "aBc"

(handler-case
    (cl-xml-vocabularies/xquery:evaluate-xquery
     "xquery version '4.0'; replace('abc', 'b', upper-case#1)"
     :readings '(:lower-arity-coercion :letter))
  (error () :refused))
;; => :REFUSED
```

The same profile as a block:
`(cl-xml-vocabularies/dom:with-readings ('(:lower-arity-coercion :letter)) …)`.
The switch applies at XPath, XQuery and XSLT 4.0 only; a function of the
same arity whose types are disjoint is refused under every reading.
