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
- `:enable-dynamic-evaluation` (on `transform`) — `xsl:evaluate` is off unless this is true
  ([SECURITY.md](../SECURITY.md)).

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
