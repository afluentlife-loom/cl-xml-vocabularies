xquery version "3.1";
(:~
 : numeric.xq — the ORACLE TABLE for `cast as xs:numeric` (XPath 3.1 §19.3.5,
 : casting to a union type; xs:numeric = union(xs:double, xs:float, xs:decimal)).
 :
 : Written once, run once on the oracle; its output is the durable artefact a
 : scratch pad's stub and held-out cells are made from. Nothing here is
 : engine-specific: any 3.1 processor answers it, and the same shape in 4.0
 : is the route for functions only a 4.0 oracle can answer.
 :
 : One <row> per input: the input's type and lexical form, and the result as
 : TYPE:VALUE (the most specific numeric primitive the value is an instance
 : of) or !CODE when the cast is refused. The engine side renders its own
 : answer the same way, so a cell compares two strings.
 :)
declare namespace err = "http://www.w3.org/2005/xqt-errors";
declare variable $oracle as xs:string external := "unrecorded";

declare function local:make($type as xs:string, $lex as xs:string) as xs:anyAtomicType {
  switch ($type)
    case "xs:string"          return xs:string($lex)
    case "xs:untypedAtomic"   return xs:untypedAtomic($lex)
    case "xs:integer"         return xs:integer($lex)
    case "xs:decimal"         return xs:decimal($lex)
    case "xs:float"           return xs:float($lex)
    case "xs:double"          return xs:double($lex)
    case "xs:boolean"         return xs:boolean($lex)
    case "xs:date"            return xs:date($lex)
    case "xs:time"            return xs:time($lex)
    case "xs:duration"        return xs:duration($lex)
    case "xs:dayTimeDuration" return xs:dayTimeDuration($lex)
    case "xs:gYear"           return xs:gYear($lex)
    case "xs:anyURI"          return xs:anyURI($lex)
    case "xs:hexBinary"       return xs:hexBinary($lex)
    case "xs:base64Binary"    return xs:base64Binary($lex)
    default return error(xs:QName("err:XPST0051"), $type)
};

declare function local:render($v as xs:anyAtomicType) as xs:string {
  (if ($v instance of xs:integer) then "xs:integer"
   else if ($v instance of xs:decimal) then "xs:decimal"
   else if ($v instance of xs:float) then "xs:float"
   else if ($v instance of xs:double) then "xs:double"
   else "other") || ":" || string($v)
};

(: The string-like inputs: a lexical grammar enumerated, plus the edges. :)
declare variable $lexicals :=
  (for $sign in ("", "+", "-"),
       $m in ("0", "12", "1.5", ".5", "1.", "007", "123456789012345678901234567890"),
       $e in ("", "e3", "E-2", "e+1"),
       $ws in ("", " ", "&#10;")
   return $ws || $sign || $m || $e || $ws,
   "INF", "-INF", "+INF", "NaN", "-0", "", " ", "abc", "1,000", "0x1F",
   "1e", "e3", "1.5.2", "--1", "1e400", "4.9e-325");

declare variable $typed := (
  ("xs:integer", "3"), ("xs:integer", "-0"), ("xs:decimal", "1.50"),
  ("xs:float", "1.5"), ("xs:float", "INF"), ("xs:float", "NaN"), ("xs:float", "-0"),
  ("xs:double", "1.5"), ("xs:double", "-INF"), ("xs:double", "NaN"), ("xs:double", "-0"),
  ("xs:boolean", "true"), ("xs:boolean", "false"), ("xs:date", "2020-01-01"),
  ("xs:time", "12:00:00"), ("xs:duration", "PT1S"), ("xs:dayTimeDuration", "PT1S"),
  ("xs:gYear", "2020"), ("xs:anyURI", "12"), ("xs:hexBinary", "0F"),
  ("xs:base64Binary", "AA==")
);

<table function="cast as xs:numeric" spec="XPath 3.1 §19.3.5" oracle="{$oracle}"
       generator="tools/literate/experiments/oracle/numeric.xq">{
  for $in in (
      (for $l in $lexicals, $t in ("xs:string", "xs:untypedAtomic") return [$t, $l]),
      (for $i in 1 to count($typed) idiv 2 return [$typed[2 * $i - 1], $typed[2 * $i]]))
  let $type := $in(1), $lex := $in(2)
  return <row type="{$type}" lexical="{$lex}" result="{
      try { local:render(local:make($type, $lex) cast as xs:numeric) }
      catch * { "!" || local-name-from-QName($err:code) }}"/>
}</table>
