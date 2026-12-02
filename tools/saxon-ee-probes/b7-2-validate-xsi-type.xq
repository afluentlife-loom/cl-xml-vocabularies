(: B7.2: validate strict over an xsi:type-derived constructed element.
   ElementTests let-bound — see the b7-1 note on the Saxon AVT quirk. :)
import schema namespace s = "http://probe.example/s1" at "probe-s1.xsd";
declare namespace xsi = "http://www.w3.org/2001/XMLSchema-instance";
let $e := validate strict { <s:poly xsi:type="s:derivedT" y="1"/> }
let $isBase := $e instance of element(*, s:baseT)
let $isDerived := $e instance of element(*, s:derivedT)
return <r probe="B7.2" isBase="{$isBase}" isDerived="{$isDerived}"/>
