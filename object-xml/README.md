# object-xml/

Any Lisp object with an XML view, navigated as XML and written as XML.

In this repository but not of the engine, as `xforms/` and
`interface-builder/` are. It is one more backend of the DOM's navigator
protocol (`src/dom/navigator.lisp`), defined from outside, so the engine's
XPath, and what is built on it (XSLT, Schematron), runs over live objects as
over a parsed document.

## The protocol (`src/protocol.lisp`)

An object says what it is as XML through six generics: `xml-kind` (document,
element, text, comment, processing instruction), `xml-name`,
`xml-attributes`, `xml-children`, `xml-text` and
`xml-namespace-declarations`. A class whose instances already are XML answers
them from what it holds: `interface-builder/src/view.lisp` does, for
storyboards and xibs. A string is text.

## The default view of a standard object (`src/standard-object.lisp`)

Any standard object without methods of its own has one:

- the object is an element named by its class, in its class's package's
  namespace: the package's own name when that is a URI (this repository's
  vocabularies), else `urn:x-common-lisp:package:NAME`;
- a slot holding a value is an attribute, in no namespace: its text the value
  itself when the slot is declared a string and holds one, else the value as
  Lisp prints it, so that it reads back the same;
- a slot holding objects is a child element named by the slot, in no
  namespace, holding the objects' elements (a list marked `lisp:type="list"`);
- an unbound slot is nothing.

`read-object` reads that view back into objects.

## Nodes (`src/navigator.lisp`)

`object-document` makes the document node of an object's view. Nodes are
made as they are reached and kept, so every route reaches the same node, as
XPath's identity and document order need. A view is a tree: an object among
its own descendants is refused with `object-graph-cycle`, never walked
forever.

```lisp
(object-xpath "//p:person[@age > 40]/@name" ada
              :namespaces '(("p" . "urn:x-common-lisp:package:MY-APP")))
```

## Verification

- OX1 (`test/ox1-standard-objects.lisp`): XPath over standard objects; written
  and read back, the same objects, written the same; XPath over the written
  text answers as over the objects; a cycle refused.
- IB1 (`interface-builder/test/`): over 92 storyboards and xibs, sixteen
  XPaths answer the same over each file's objects as over the file.
