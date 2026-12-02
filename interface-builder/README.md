# interface-builder/

Interface Builder documents (`.storyboard`, `.xib`) as Lisp objects, and back.

In this repository but not of the engine, as `xforms/` is: the engine depends
on nothing here, and this reads with `cl-xml-vocabularies/dom` alone.

## What it does

- **Reads** a storyboard or xib into instances of CLOS classes. Each element
  name is a class, each attribute a slot of it. There is no schema: a class is
  defined the first time its element is met, and grows a slot the first time
  one of its elements carries a new attribute. CLOS brings the instances made
  before up to date.
- **One vocabulary per platform.** A storyboard and a xib are one grammar
  under two file names; what decides the classes is the platform, which the
  root's `type` names (`com.apple.InterfaceBuilder3.CocoaTouch.Storyboard.XIB`
  is CocoaTouch). Each platform's names live in a package named by its URI,
  `urn:x-cl-xml-vocabularies:interface-builder:cocoa-touch`, so a UIKit
  `slider` and an AppKit `slider` are different classes. A document without a
  type is placed by its extension. A namespaced attribute's name lives in its
  namespace's package.
- **Writes** objects as Interface Builder writes them: its declaration, four
  spaces an indent, empty elements closed in place, text kept exactly, a final
  newline. A document Interface Builder wrote comes back byte for byte, and an
  element made in Lisp is written as Interface Builder would write it.

```lisp
(let* ((document (read-ib-file "Main.storyboard"))
       (slider (find-the-slider (document-root document))))
  (setf (ib-attribute slider "maxValue") "21")
  (write-ib-file document "Main.storyboard"))
```

- **Navigates as XML.** The objects answer `object-xml`'s protocol
  (`src/view.lisp`), so the engine's XPath runs over a storyboard held as
  objects as over the file: `(object-xpath "//slider/@maxValue" document)`.

## Verification: IB1

`test/ib1-round-trip.lisp`, over a corpus of storyboards and xibs (by default
selvedge's `selvedge-studio/xcode-storyboard`, beside this repository; set
`IB_CORPUS` for another):

- every file reads, or is refused as ibtool refuses it;
- its content survives being written and read again;
- every file Interface Builder wrote is written back byte for byte;
- ibtool says of every written file what it says of the original (macOS);
- sixteen XPaths answer the same over each file's objects as over the file.

```lisp
(ql:quickload "cl-xml-vocabularies-interface-builder/test")
(cl-xml-vocabularies/interface-builder/test:run)
```
