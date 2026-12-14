module namespace geo="urn:geo-f"; import schema namespace g="urn:s" at "s_int.xsd"; declare function geo:u() { data(validate strict { <e xmlns="urn:s">5</e> }) instance of xs:integer };
