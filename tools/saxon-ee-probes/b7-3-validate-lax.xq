(: B7.3: validate lax with no matching declaration — untyped result.
   ElementTests let-bound — see the b7-1 note on the Saxon AVT quirk. :)
import schema namespace s = "http://probe.example/s1" at "probe-s1.xsd";
let $e := validate lax { <unknownEl>x</unknownEl> }
let $elemUntyped := $e instance of element(*, xs:untyped)
let $dataUntyped := data($e) instance of xs:untypedAtomic
return <r probe="B7.3" elemUntyped="{$elemUntyped}" dataUntyped="{$dataUntyped}"/>
