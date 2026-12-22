<?xml version="1.0" encoding="UTF-8"?>
<!-- witness-lib.xsl — GUARDS as formulas, and the smallest data that makes a set of them hold.
     Included by solve-witness.xsl and check-navigation.xsl.

     A guard is never parsed here: the engine reads it (xfc:xqueryx, the XForms compiler's
     extension function, lends the engine's XPath parser to a stylesheet and answers XQueryX) and
     this module reads the XQueryX. THE CLASS IT SOLVES — anything else is UNKNOWN, with the
     construct named, and is never guessed at:
       a LEAF        a path of child steps with name tests from the instance's root element (or
                     from / through the root's name), or "." in a bind's constraint;
       an ATOM       a leaf, string(leaf) or normalize-space(leaf) compared (= != < <= > >=, or
                     eq ne lt le gt ge) with a string literal; a leaf or number(leaf) with a
                     numeric literal; string-length(leaf) with an integer; a leaf = or != a
                     sequence of literals; contains(leaf, 'literal'); leaf = or != leaf;
       a FORMULA     atoms under and, or, not(), true(), false().
     Not solved (UNKNOWN): regular expressions (matches, replace, tokenize), arithmetic, any other
     function (count, sum, In(), current-date(), …), predicates and other axes, variables ($…),
     a bare path as an existence test.

     A formula is expanded to a disjunction of conjunctions (W:DNF). A conjunction is SOLVED leaf
     by leaf, in order of first mention: a leaf keeps its initial value when that satisfies its
     atoms (fewest leaves changed), else takes the FIRST value of this order that satisfies them
     and every leaf = / != leaf atom with a leaf already chosen: the literals its atoms name (in
     the order written), the bounds its numeric atoms name, a string of 'a's of a length its
     length atoms name; then the integers 0 to 10 (when a numeric atom or an xs:integer type
     reads it); then '', 'a' to 'z'. A leaf typed xs:integer by a bind takes integers only. A
     leaf given a POOL (the values the chart can write there) takes only values from its pool.
     "Smallest" means exactly this order; it is not "plausible": a user would not type "@". -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:map="http://www.w3.org/2005/xpath-functions/map"
    xmlns:xqx="http://www.w3.org/2005/XQueryX"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    xmlns:f="urn:cl-xml-vocabularies:navigation/formula"
    xmlns:w="urn:cl-xml-vocabularies:navigation/witness"
    exclude-result-prefixes="#all">

  <!-- the repository's root as a URI (render.lisp passes it): the documents name one another
       relative to it, so what is written names no machine's layout -->
  <xsl:param name="root" as="xs:string" select="''"/>

  <xsl:function name="w:rel" as="xs:string">
    <xsl:param name="uri" as="xs:string"/>
    <xsl:sequence select="if ($root ne '' and starts-with($uri, $root)) then substring-after($uri, $root) else $uri"/>
  </xsl:function>

  <xsl:function name="w:abs" as="xs:string">
    <xsl:param name="ref" as="xs:string"/>
    <xsl:sequence select="if ($root ne '') then string(resolve-uri($ref, $root)) else $ref"/>
  </xsl:function>

  <xsl:variable name="w:ops" as="map(xs:string, xs:string)" select="map{
      'equalOp': 'eq', 'notEqualOp': 'ne', 'lessThanOp': 'lt', 'lessThanOrEqualOp': 'le',
      'greaterThanOp': 'gt', 'greaterThanOrEqualOp': 'ge',
      'eqOp': 'eq', 'neOp': 'ne', 'ltOp': 'lt', 'leOp': 'le', 'gtOp': 'gt', 'geOp': 'ge'}"/>
  <xsl:variable name="w:swap" as="map(xs:string, xs:string)"
                select="map{'eq': 'eq', 'ne': 'ne', 'lt': 'gt', 'le': 'ge', 'gt': 'lt', 'ge': 'le'}"/>

  <!-- ===================================================================== reading a guard -->

  <!-- EXPR as a formula; DOT is the leaf "." stands for (a constraint's bound node), or () -->
  <xsl:function name="w:formula" as="element()">
    <xsl:param name="expr" as="xs:string?"/>
    <xsl:param name="root" as="xs:string"/>
    <xsl:param name="dot" as="xs:string?"/>
    <xsl:choose>
      <xsl:when test="normalize-space($expr) = ''"><f:true/></xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="w:f(xfc:xqueryx($expr)//xqx:queryBody/*, $root, $dot)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <xsl:function name="w:unknown" as="element(f:unknown)">
    <xsl:param name="why" as="xs:string"/>
    <f:unknown why="{$why}"/>
  </xsl:function>

  <xsl:function name="w:f" as="element()">
    <xsl:param name="x" as="element()"/>
    <xsl:param name="root" as="xs:string"/>
    <xsl:param name="dot" as="xs:string?"/>
    <xsl:variable name="name" select="local-name($x)"/>
    <xsl:variable name="fn" select="string($x/self::xqx:functionCallExpr/xqx:functionName)"/>
    <xsl:variable name="args" select="$x/xqx:arguments/*"/>
    <xsl:choose>
      <xsl:when test="$name = ('andOp', 'orOp')">
        <xsl:element name="f:{if ($name = 'andOp') then 'and' else 'or'}">
          <xsl:sequence select="w:f($x/xqx:firstOperand/*, $root, $dot), w:f($x/xqx:secondOperand/*, $root, $dot)"/>
        </xsl:element>
      </xsl:when>
      <xsl:when test="$name = 'parenthesizedExpr' and count($x/*) eq 1">
        <xsl:sequence select="w:f($x/*, $root, $dot)"/>
      </xsl:when>
      <xsl:when test="$fn = 'not' and count($args) eq 1"><f:not><xsl:sequence select="w:f($args, $root, $dot)"/></f:not></xsl:when>
      <xsl:when test="$fn = 'boolean' and count($args) eq 1"><xsl:sequence select="w:f($args, $root, $dot)"/></xsl:when>
      <xsl:when test="$fn = 'true' and empty($args)"><f:true/></xsl:when>
      <xsl:when test="$fn = 'false' and empty($args)"><f:false/></xsl:when>
      <xsl:when test="$fn = 'contains' and count($args) eq 2">
        <xsl:variable name="l" select="w:leaf($args[1], $root, $dot)"/>
        <xsl:sequence select="if (exists($l) and $args[2]/self::xqx:stringConstantExpr)
                              then w:atom($l, 'contains', 'eq', string($args[2]/xqx:value))
                              else w:unknown('contains() not of a leaf and a string literal')"/>
      </xsl:when>
      <xsl:when test="$fn">
        <xsl:sequence select="w:unknown(concat('a call of ', $fn, '()'))"/>
      </xsl:when>
      <xsl:when test="map:contains($w:ops, $name)">
        <xsl:sequence select="w:comparison($w:ops($name), $x/xqx:firstOperand/*, $x/xqx:secondOperand/*, $root, $dot)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="w:unknown(concat('an expression of the kind ', $name))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- a leaf's path from the root element's children, or () -->
  <xsl:function name="w:leaf" as="xs:string?">
    <xsl:param name="x" as="element()"/>
    <xsl:param name="root" as="xs:string"/>
    <xsl:param name="dot" as="xs:string?"/>
    <xsl:choose>
      <xsl:when test="$x/self::xqx:contextItemExpr"><xsl:sequence select="$dot"/></xsl:when>
      <xsl:when test="$x/self::xqx:pathExpr">
        <xsl:variable name="steps" select="$x/xqx:stepExpr"/>
        <xsl:variable name="simple" select="every $s in $steps satisfies
            (string($s/xqx:xpathAxis) = 'child' and $s/xqx:nameTest and count($s/*) eq 2)"/>
        <xsl:variable name="names" select="$steps/xqx:nameTest/string()"/>
        <xsl:variable name="rooted" select="exists($x/xqx:rootExpr)"/>
        <xsl:sequence select="
          if (not($simple) or empty($names) or count($x/*) ne count($steps) + (if ($rooted) then 1 else 0)) then ()
          else if ($rooted) then (if ($names[1] = $root and count($names) gt 1) then string-join(subsequence($names, 2), '/') else ())
          else string-join($names, '/')"/>
      </xsl:when>
      <xsl:otherwise><xsl:sequence select="()"/></xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- a comparison's side: (leaf, how it is read) or () -->
  <xsl:function name="w:side" as="xs:string*">
    <xsl:param name="x" as="element()"/>
    <xsl:param name="root" as="xs:string"/>
    <xsl:param name="dot" as="xs:string?"/>
    <xsl:variable name="fn" select="string($x/self::xqx:functionCallExpr/xqx:functionName)"/>
    <xsl:variable name="args" select="$x/xqx:arguments/*"/>
    <xsl:variable name="inner" select="if (count($args) eq 1) then w:leaf($args, $root, $dot) else ()"/>
    <xsl:sequence select="
      if ($fn = ('string', 'normalize-space', 'number', 'string-length') and exists($inner))
        then ($inner, if ($fn = 'string') then 'string' else if ($fn = 'normalize-space') then 'norm'
                      else if ($fn = 'number') then 'number' else 'length')
      else if (not($fn) and exists(w:leaf($x, $root, $dot))) then (w:leaf($x, $root, $dot), 'leaf')
      else ()"/>
  </xsl:function>

  <!-- a side's literals: ('s'|'n', value)* or () -->
  <xsl:function name="w:literals" as="xs:string*">
    <xsl:param name="x" as="element()"/>
    <xsl:sequence select="
      if ($x/self::xqx:stringConstantExpr) then ('s', string($x/xqx:value))
      else if ($x/(self::xqx:integerConstantExpr | self::xqx:decimalConstantExpr | self::xqx:doubleConstantExpr)) then ('n', string($x/xqx:value))
      else if ($x/self::xqx:unaryMinusOp/xqx:operand/(xqx:integerConstantExpr | xqx:decimalConstantExpr)) then ('n', concat('-', $x/xqx:operand/*/xqx:value))
      else if ($x/self::xqx:sequenceExpr and (every $k in $x/* satisfies exists(w:literals($k))))
        then $x/* ! w:literals(.)
      else ()"/>
  </xsl:function>

  <xsl:function name="w:atom" as="element(f:atom)">
    <xsl:param name="leaf" as="xs:string"/>
    <xsl:param name="fn" as="xs:string"/>
    <xsl:param name="op" as="xs:string"/>
    <xsl:param name="value" as="xs:string"/>
    <f:atom leaf="{$leaf}" fn="{$fn}" op="{$op}" value="{$value}"/>
  </xsl:function>

  <xsl:function name="w:comparison" as="element()">
    <xsl:param name="op" as="xs:string"/>
    <xsl:param name="a" as="element()"/>
    <xsl:param name="b" as="element()"/>
    <xsl:param name="root" as="xs:string"/>
    <xsl:param name="dot" as="xs:string?"/>
    <xsl:variable name="sa" select="w:side($a, $root, $dot)"/>
    <xsl:variable name="sb" select="w:side($b, $root, $dot)"/>
    <xsl:variable name="la" select="w:literals($a)"/>
    <xsl:variable name="lb" select="w:literals($b)"/>
    <xsl:choose>
      <xsl:when test="exists($sa) and exists($lb)"><xsl:sequence select="w:side-op($sa, $op, $lb)"/></xsl:when>
      <xsl:when test="exists($sb) and exists($la)"><xsl:sequence select="w:side-op($sb, $w:swap($op), $la)"/></xsl:when>
      <xsl:when test="$sa[2] = ('leaf', 'string') and $sb[2] = ('leaf', 'string') and $op = ('eq', 'ne')">
        <f:atom leaf="{$sa[1]}" fn="pair" op="{$op}" other="{$sb[1]}" value=""/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="w:unknown('a comparison not of a leaf with literals or with another leaf')"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- SIDE (leaf, how) OP literals: one atom per literal, joined as a general comparison is
       (existentially: = and != alike are "some literal") -->
  <xsl:function name="w:side-op" as="element()">
    <xsl:param name="side" as="xs:string+"/>
    <xsl:param name="op" as="xs:string"/>
    <xsl:param name="lits" as="xs:string+"/>
    <xsl:variable name="kinds" select="$lits[position() mod 2 eq 1]"/>
    <xsl:variable name="values" select="$lits[position() mod 2 eq 0]"/>
    <xsl:variable name="how" select="$side[2]"/>
    <xsl:variable name="atoms" as="element()*">
      <xsl:for-each select="1 to count($values)">
        <xsl:variable name="k" select="$kinds[current()]"/>
        <xsl:variable name="v" select="$values[current()]"/>
        <xsl:choose>
          <xsl:when test="$how = 'length' and $k = 'n'"><xsl:sequence select="w:atom($side[1], 'length', $op, $v)"/></xsl:when>
          <xsl:when test="$how = 'number' and $k = 'n'"><xsl:sequence select="w:atom($side[1], 'number', $op, $v)"/></xsl:when>
          <xsl:when test="$how = 'leaf' and $k = 'n'"><xsl:sequence select="w:atom($side[1], 'general-number', $op, $v)"/></xsl:when>
          <xsl:when test="$how = ('leaf', 'string') and $k = 's'"><xsl:sequence select="w:atom($side[1], 'string', $op, $v)"/></xsl:when>
          <xsl:when test="$how = 'norm' and $k = 's'"><xsl:sequence select="w:atom($side[1], 'norm', $op, $v)"/></xsl:when>
          <xsl:otherwise><xsl:sequence select="w:unknown(concat('a ', $how, ' compared with a literal of another type'))"/></xsl:otherwise>
        </xsl:choose>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="if (count($atoms) eq 1) then $atoms else w:join('or', $atoms)"/>
  </xsl:function>

  <xsl:function name="w:join" as="element()">
    <xsl:param name="how" as="xs:string"/>
    <xsl:param name="parts" as="element()*"/>
    <xsl:element name="f:{$how}"><xsl:sequence select="$parts"/></xsl:element>
  </xsl:function>

  <!-- ========================================================================== negation -->

  <xsl:function name="w:neg" as="element()">
    <xsl:param name="x" as="element()"/>
    <xsl:choose>
      <xsl:when test="$x/self::f:and"><f:or><xsl:sequence select="$x/* ! w:neg(.)"/></f:or></xsl:when>
      <xsl:when test="$x/self::f:or"><f:and><xsl:sequence select="$x/* ! w:neg(.)"/></f:and></xsl:when>
      <xsl:when test="$x/self::f:not"><xsl:sequence select="$x/*"/></xsl:when>
      <xsl:when test="$x/self::f:true"><f:false/></xsl:when>
      <xsl:when test="$x/self::f:false"><f:true/></xsl:when>
      <xsl:when test="$x/self::f:atom">
        <f:atom>
          <xsl:sequence select="$x/@* except $x/@neg"/>
          <xsl:if test="not($x/@neg = 'true')"><xsl:attribute name="neg" select="'true'"/></xsl:if>
        </f:atom>
      </xsl:when>
      <xsl:otherwise><xsl:sequence select="$x"/></xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- ==================================================================== disjunctive form -->

  <!-- X as conjunctions (f:and of atoms and unknowns); () when it can never hold -->
  <xsl:function name="w:dnf" as="element(f:and)*">
    <xsl:param name="x" as="element()"/>
    <xsl:choose>
      <xsl:when test="$x/self::f:true"><f:and/></xsl:when>
      <xsl:when test="$x/self::f:false"/>
      <xsl:when test="$x/(self::f:atom | self::f:unknown)"><f:and><xsl:sequence select="$x"/></f:and></xsl:when>
      <xsl:when test="$x/self::f:not"><xsl:sequence select="w:dnf(w:neg($x/*))"/></xsl:when>
      <xsl:when test="$x/self::f:or"><xsl:sequence select="$x/* ! w:dnf(.)"/></xsl:when>
      <xsl:when test="$x/self::f:and">
        <xsl:sequence select="w:product($x/* ! w:wrap(w:dnf(.)))"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>

  <xsl:function name="w:wrap" as="element(f:or)">
    <xsl:param name="conjs" as="element(f:and)*"/>
    <f:or><xsl:sequence select="$conjs"/></f:or>
  </xsl:function>

  <!-- the product of disjunctions (each an f:or of f:and), as conjunctions -->
  <xsl:function name="w:product" as="element(f:and)*">
    <xsl:param name="ors" as="element(f:or)*"/>
    <xsl:choose>
      <xsl:when test="empty($ors)"><f:and/></xsl:when>
      <xsl:otherwise>
        <xsl:variable name="rest" select="w:product(tail($ors))"/>
        <xsl:for-each select="head($ors)/f:and">
          <xsl:variable name="c" select="."/>
          <xsl:for-each select="$rest">
            <f:and><xsl:sequence select="$c/*, ./*"/></f:and>
          </xsl:for-each>
        </xsl:for-each>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- ========================================================================== values -->

  <xsl:function name="w:cmp" as="xs:boolean">
    <xsl:param name="a"/>
    <xsl:param name="op" as="xs:string"/>
    <xsl:param name="b"/>
    <xsl:sequence select="
      if ($op = 'eq') then $a = $b else if ($op = 'ne') then $a != $b
      else if ($op = 'lt') then $a &lt; $b else if ($op = 'le') then $a &lt;= $b
      else if ($op = 'gt') then $a &gt; $b else $a &gt;= $b"/>
  </xsl:function>

  <!-- does ATOM hold when the leaves have VALS (leaf -> string)? -->
  <xsl:function name="w:holds" as="xs:boolean">
    <xsl:param name="a" as="element(f:atom)"/>
    <xsl:param name="vals" as="map(xs:string, xs:string)"/>
    <xsl:variable name="v" select="string($vals(string($a/@leaf)))"/>
    <xsl:variable name="op" select="string($a/@op)"/>
    <xsl:variable name="raw" as="xs:boolean" select="
      if ($a/@fn = 'string') then w:cmp($v, $op, string($a/@value))
      else if ($a/@fn = 'norm') then w:cmp(normalize-space($v), $op, string($a/@value))
      else if ($a/@fn = 'number') then w:cmp(number($v), $op, xs:double($a/@value))
      else if ($a/@fn = 'general-number') then ($v castable as xs:double and w:cmp(xs:double($v), $op, xs:double($a/@value)))
      else if ($a/@fn = 'length') then w:cmp(string-length($v), $op, xs:integer($a/@value))
      else if ($a/@fn = 'contains') then contains($v, string($a/@value))
      else if ($a/@fn = 'pair') then w:cmp($v, $op, string($vals(string($a/@other))))
      else false()"/>
    <xsl:sequence select="if ($a/@neg = 'true') then not($raw) else $raw"/>
  </xsl:function>

  <!-- CONJ with the leaves KNOWN (leaf -> value) read: () when an atom on them fails; else the
       atoms left, a pair atom with one side known turned into a string atom on the other -->
  <xsl:function name="w:fold" as="element(f:and)?">
    <xsl:param name="conj" as="element(f:and)"/>
    <xsl:param name="known" as="map(xs:string, xs:string)"/>
    <xsl:variable name="decided" select="$conj/f:atom[map:contains($known, string(@leaf)) and (not(@other) or map:contains($known, string(@other)))]"/>
    <xsl:if test="every $a in $decided satisfies w:holds($a, $known)">
      <f:and>
        <xsl:for-each select="$conj/* except $decided">
          <xsl:choose>
            <xsl:when test="self::f:atom[@fn = 'pair'][map:contains($known, string(@leaf)) or map:contains($known, string(@other))]">
              <xsl:variable name="mine" select="if (map:contains($known, string(@leaf))) then string(@other) else string(@leaf)"/>
              <xsl:variable name="theirs" select="if (map:contains($known, string(@leaf))) then string(@leaf) else string(@other)"/>
              <f:atom leaf="{$mine}" fn="string" op="{@op}" value="{$known($theirs)}">
                <xsl:sequence select="@neg"/>
              </f:atom>
            </xsl:when>
            <xsl:otherwise><xsl:sequence select="."/></xsl:otherwise>
          </xsl:choose>
        </xsl:for-each>
      </f:and>
    </xsl:if>
  </xsl:function>

  <!-- ========================================================================== solving -->

  <xsl:function name="w:candidates" as="xs:string*">
    <xsl:param name="leaf" as="xs:string"/>
    <xsl:param name="atoms" as="element(f:atom)*"/>
    <xsl:param name="initial" as="xs:string"/>
    <xsl:param name="integer" as="xs:boolean"/>
    <xsl:variable name="pos" select="$atoms[not(@neg = 'true')]"/>
    <xsl:variable name="numeric" select="$integer or exists($atoms[@fn = ('number', 'general-number')])"/>
    <xsl:variable name="hints" as="xs:string*">
      <xsl:for-each select="$pos">
        <xsl:choose>
          <xsl:when test="@fn = ('string', 'norm', 'contains') and @op = 'eq'"><xsl:sequence select="string(@value)"/></xsl:when>
          <xsl:when test="@fn = 'length' and @op = ('eq', 'ge')"><xsl:sequence select="string-join((1 to xs:integer(@value)) ! 'a')"/></xsl:when>
          <xsl:when test="@fn = 'length' and @op = 'gt'"><xsl:sequence select="string-join((0 to xs:integer(@value)) ! 'a')"/></xsl:when>
          <xsl:when test="@fn = ('number', 'general-number') and @op = ('eq', 'ge', 'le')"><xsl:sequence select="string(xs:integer(ceiling(xs:double(@value))))"/></xsl:when>
          <xsl:when test="@fn = ('number', 'general-number') and @op = 'gt'"><xsl:sequence select="string(xs:integer(floor(xs:double(@value))) + 1)"/></xsl:when>
          <xsl:when test="@fn = ('number', 'general-number') and @op = 'lt'"><xsl:sequence select="string(xs:integer(ceiling(xs:double(@value))) - 1)"/></xsl:when>
        </xsl:choose>
      </xsl:for-each>
    </xsl:variable>
    <xsl:variable name="all" select="distinct-values(($initial, $hints,
        if ($numeric) then (0 to 10) ! string(.) else (),
        '', string-to-codepoints('abcdefghijklmnopqrstuvwxyz') ! codepoints-to-string(.)))"/>
    <xsl:sequence select="if ($integer) then $all[. castable as xs:integer] else $all"/>
  </xsl:function>

  <!-- the smallest values making CONJ hold: f:solution (the leaves changed from INITIAL), or
       f:unsolved (no value in the order satisfies) or f:unknown (outside the class) -->
  <xsl:function name="w:solve" as="element()">
    <xsl:param name="conj" as="element(f:and)"/>
    <xsl:param name="initial" as="map(xs:string, xs:string)"/>
    <xsl:param name="integers" as="xs:string*"/>
    <xsl:param name="pools" as="map(xs:string, xs:string*)"/>
    <xsl:choose>
      <xsl:when test="$conj/f:unknown"><xsl:sequence select="($conj/f:unknown)[1]"/></xsl:when>
      <xsl:otherwise>
        <xsl:variable name="leaves" select="distinct-values($conj/f:atom/(@leaf, @other)[. ne ''] ! string(.))"/>
        <xsl:iterate select="$leaves">
          <xsl:param name="vals" as="map(xs:string, xs:string)" select="$initial"/>
          <xsl:param name="done" as="xs:string*" select="()"/>
          <xsl:on-completion>
            <f:solution changed="{count($leaves[$vals(.) ne string($initial(.))])}">
              <xsl:for-each select="$leaves[$vals(.) ne string($initial(.))]">
                <f:set leaf="{.}" value="{$vals(.)}"/>
              </xsl:for-each>
            </f:solution>
          </xsl:on-completion>
          <xsl:variable name="leaf" select="."/>
          <xsl:variable name="mine" select="$conj/f:atom[(@leaf = $leaf and (not(@other) or @other = $done))
                                                         or (@other = $leaf and @leaf = $done)]"/>
          <xsl:variable name="cands" select="if (map:contains($pools, $leaf)) then $pools($leaf)
              else w:candidates($leaf, $conj/f:atom[@leaf = $leaf][not(@other)], string($initial($leaf)), $leaf = $integers)"/>
          <xsl:variable name="pick" select="(for $c in $cands return
              if (every $a in $mine satisfies w:holds($a, map:put($vals, $leaf, $c))) then $c else ())[1]"/>
          <xsl:choose>
            <xsl:when test="empty($pick)">
              <xsl:break><f:unsolved leaf="{$leaf}"/></xsl:break>
            </xsl:when>
            <xsl:otherwise>
              <xsl:next-iteration>
                <xsl:with-param name="vals" select="map:put($vals, $leaf, $pick)"/>
                <xsl:with-param name="done" select="($done, $leaf)"/>
              </xsl:next-iteration>
            </xsl:otherwise>
          </xsl:choose>
        </xsl:iterate>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- the best solution among CONJS: fewest leaves changed, the first on a tie; else the first
       unknown; else f:unsolved -->
  <xsl:function name="w:best" as="element()">
    <xsl:param name="conjs" as="element(f:and)*"/>
    <xsl:param name="initial" as="map(xs:string, xs:string)"/>
    <xsl:param name="integers" as="xs:string*"/>
    <xsl:param name="pools" as="map(xs:string, xs:string*)"/>
    <xsl:variable name="tried" select="$conjs ! w:solve(., $initial, $integers, $pools)"/>
    <xsl:variable name="sols" select="$tried[self::f:solution]"/>
    <xsl:variable name="none" as="element(f:unsolved)"><f:unsolved leaf=""/></xsl:variable>
    <xsl:sequence select="
      if (exists($sols)) then (for $s in $sols return $s[xs:integer(@changed) eq min($sols/xs:integer(@changed))])[1]
      else if ($tried[self::f:unknown]) then $tried[self::f:unknown][1]
      else ($tried[self::f:unsolved], $none)[1]"/>
  </xsl:function>

  <!-- ============================================================ the form's side of it -->

  <!-- the instance's leaves and their initial values: path from the root element -> string -->
  <xsl:function name="w:initial" as="map(xs:string, xs:string)">
    <xsl:param name="root" as="element()"/>
    <xsl:sequence select="map:merge($root//*[not(*)] ! map:entry(
        string-join(ancestor-or-self::*[ancestor::* intersect $root]/local-name(), '/'), string(.)))"/>
  </xsl:function>
</xsl:stylesheet>
