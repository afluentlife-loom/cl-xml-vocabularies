(: B7.1: XQuery import schema + validate strict — the entry-level
   decision input for item (11).
   NOTE the let-bindings: Saxon 12.3 refuses an ElementTest inside a
   direct constructor's attribute value template with a spurious
   "No schema has been imported for namespace 'http://saxon.sf.net/'"
   (measured 2026-09-01); the same expression in a let clause parses. :)
import schema namespace s = "http://probe.example/s1" at "probe-s1.xsd";
let $e := validate strict { <s:typedInt>7</s:typedInt> }
let $dataTyped := data($e) instance of xs:integer
let $elemTyped := $e instance of element(*, xs:integer)
return <r probe="B7.1" dataTyped="{$dataTyped}" elemTyped="{$elemTyped}"/>
