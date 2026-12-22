<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/xsl/depend.xsl — the DEPEND pass of the XForms compiler (Q4; XL4,
     2026-10-16): for each expression, the instance nodes it references, as
     PATHS, read off the expression's XQueryX.

     XForms 1.1 §7.3 defines a reference: "An XPath expression references a
     node of instance data if the node is selected during the evaluation of
     the expression. A node is selected by matching an XPath NodeTest or by
     being returned by a function call." So every step's result is a read
     (the intermediate steps too: in a[@attr='X']/b both a and a/@attr are
     referenced), a predicate's own reads are reads, and a predicate never
     narrows a path ("Once selected, a node is considered to be referenced
     even if a filter expression subsequently excludes the node"). index()
     references the repeat-index node, a read of its own kind.

     A PATH is "INSTANCE-KEY#/STEP/STEP…": each STEP an expanded name
     Q{uri}local (an attribute @Q{uri}local), `*' for a wildcard or a kind
     test, `**' for any number of steps (descendant, descendant-or-self).
     Positions and predicates are not in a path: it is the NodeTest pattern,
     the granularity XForms 1.1 §7.3 references by.

     The walk answers, for one XQueryX expression element, a sequence of
       <v p=""/>            a node path the expression's VALUE may be
       <r p="" self="true"?/>  a node path it references (self: the
                            context node itself, reached by `.' or
                            current() without navigation — XForms 1.1
                            Appendix C.1: "Vertex v is excluded from its own
                            depList to allow self-references")
       <a p=""/>            a node path whose nodes the expression ATOMIZES
                            (its VALUE READS): a <v> consumed by an
                            operator, a function's argument, a predicate,
                            a condition, a where or order by, or the
                            expression's own result. Its string value
                            is made from its descendants, so a change
                            inside such a node is a change to it
                            (form-model.lisp's change marking).
       <i repeat=""/>       index('repeat')
       <d why=""/>          something the walk cannot resolve statically:
                            the expression depends on everything (the
                            ladder's floor, §4.3 of the design note)
     The expression's XQueryX comes through xfc:module, the compiler's ONE
     seam onto xfc:xqueryx or its sidecar. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:map="http://www.w3.org/2005/xpath-functions/map"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    xmlns:xqx="http://www.w3.org/2005/XQueryX"
    exclude-result-prefixes="#all">

  <!-- The sidecar's URI, for a processor without xfc:xqueryx: the form's
       expressions already turned into XQueryX (xfc-sidecar-text). -->
  <xsl:param name="sidecar" as="xs:string" select="''"/>

  <!-- THE SEAM: EXPR's XQueryX module, its prefixes those in scope at SCOPE.
       The extension function where it is available, else the sidecar —
       chosen by use-when, since a call to an unavailable extension function
       is a static error outside XSLT 1.0 behaviour (XSLT 3.0 §24.1.2). An
       expression neither can read is the empty sequence: it depends on
       everything. -->
  <xsl:function name="xfc:module" as="element()?">
    <xsl:param name="expr" as="xs:string"/>
    <xsl:param name="scope" as="element()"/>
    <xsl:try use-when="function-available('xfc:xqueryx', 2)">
      <xsl:sequence select="xfc:xqueryx($expr,
                              map:merge(for $p in in-scope-prefixes($scope)[. ne '' and . ne 'xml']
                                        return map{$p: string(namespace-uri-for-prefix($p, $scope))}))/xqx:module"/>
      <xsl:catch select="()"/>
    </xsl:try>
    <xsl:sequence use-when="not(function-available('xfc:xqueryx', 2))"
                  select="(doc($sidecar)/xfc:sidecar/xfc:expression[@text = $expr]/xqx:module)[1]"/>
  </xsl:function>

  <!-- A path's instance part and its steps. -->
  <xsl:function name="xfc:path-instance" as="xs:string">
    <xsl:param name="p" as="xs:string"/>
    <xsl:sequence select="substring-before($p, '#')"/>
  </xsl:function>

  <!-- A path's steps: split at each `/' OUTSIDE a Q{…}, since a namespace
       URI carries slashes of its own (http://…). -->
  <xsl:function name="xfc:path-steps" as="xs:string*">
    <xsl:param name="p" as="xs:string"/>
    <xsl:sequence select="analyze-string(substring-after($p, '#'), '/(@?Q\{[^}]*\}[^/]*|@?\*\*?)')
                          /Q{http://www.w3.org/2005/xpath-functions}match
                          /Q{http://www.w3.org/2005/xpath-functions}group[@nr = 1] ! string(.)"/>
  </xsl:function>

  <xsl:function name="xfc:make-path" as="xs:string">
    <xsl:param name="instance" as="xs:string"/>
    <xsl:param name="steps" as="xs:string*"/>
    <xsl:sequence select="concat($instance, '#', string-join(for $s in $steps return concat('/', $s), ''))"/>
  </xsl:function>

  <!-- A node test as a step: Q{uri}local for a name test, the prefix
       resolved by the module's own prolog (an unprefixed name is in no
       namespace, as in XPath 1.0); `*' for a wildcard or a kind test. -->
  <xsl:function name="xfc:step-name" as="xs:string">
    <xsl:param name="test" as="element()"/>
    <xsl:sequence select="if ($test/self::xqx:nameTest)
                          then concat('Q{',
                                      string(($test/ancestor::xqx:mainModule/xqx:prolog/xqx:namespaceDecl
                                               [xqx:prefix = string($test/@xqx:prefix)]/xqx:uri)[1]),
                                      '}', normalize-space($test))
                          else '*'"/>
  </xsl:function>

  <!-- PATHS after one axis step with node test NAME; `?' where the axis
       cannot be followed statically. -->
  <xsl:function name="xfc:apply-axis" as="xs:string*">
    <xsl:param name="paths" as="xs:string*"/>
    <xsl:param name="axis" as="xs:string"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:for-each select="$paths">
      <xsl:variable name="steps" select="xfc:path-steps(.)"/>
      <xsl:variable name="i" select="xfc:path-instance(.)"/>
      <xsl:choose>
        <xsl:when test=". eq '?'"><xsl:sequence select="'?'"/></xsl:when>
        <xsl:when test="$axis eq 'child'"><xsl:sequence select="xfc:make-path($i, ($steps, $name))"/></xsl:when>
        <xsl:when test="$axis eq 'attribute'"><xsl:sequence select="xfc:make-path($i, ($steps, concat('@', $name)))"/></xsl:when>
        <xsl:when test="$axis eq 'self'"><xsl:sequence select="."/></xsl:when>
        <xsl:when test="$axis eq 'parent'">
          <xsl:sequence select="if (empty($steps)) then () else xfc:make-path($i, $steps[position() lt last()])"/>
        </xsl:when>
        <xsl:when test="$axis = ('descendant', 'descendant-or-self')">
          <xsl:sequence select="xfc:make-path($i, ($steps, '**'))"/>
        </xsl:when>
        <xsl:otherwise><xsl:sequence select="'?'"/></xsl:otherwise>
      </xsl:choose>
    </xsl:for-each>
  </xsl:function>

  <!-- Each path as a read; `?' as the floor. SELF marks a read of the
       origin reached without navigation. -->
  <xsl:function name="xfc:reads-of" as="element()*">
    <xsl:param name="paths" as="xs:string*"/>
    <xsl:param name="self" as="xs:boolean"/>
    <xsl:param name="why" as="xs:string"/>
    <xsl:for-each select="$paths">
      <xsl:choose>
        <xsl:when test=". eq '?'"><d why="{$why}"/></xsl:when>
        <xsl:otherwise>
          <r p="{.}"><xsl:if test="$self"><xsl:attribute name="self" select="'true'"/></xsl:if></r>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:for-each>
  </xsl:function>

  <!-- OUT with each value path <v> turned into a value read <a>: the
       nodes OUT's expression may be are consumed here (atomized, or tested,
       which is read as atomized: a superset is safe). -->
  <xsl:function name="xfc:consume" as="element()*">
    <xsl:param name="out" as="element()*"/>
    <xsl:sequence select="$out[not(self::v)]"/>
    <xsl:for-each select="$out/self::v"><a p="{@p}"/></xsl:for-each>
  </xsl:function>

  <!-- The walk (see the header). CTX the context paths, ORIGIN the
       expression's own context (current()), VARS in-scope variables to
       paths, INSTANCES the model's instance table (instance elements with
       @key, @id, @root). -->
  <xsl:function name="xfc:walk" as="element()*">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="ctx" as="xs:string*"/>
    <xsl:param name="origin" as="xs:string*"/>
    <xsl:param name="vars" as="map(*)"/>
    <xsl:param name="instances" as="element()*"/>
    <xsl:variable name="name" select="local-name($e)"/>
    <xsl:choose>
      <xsl:when test="$name = ('stringConstantExpr', 'integerConstantExpr', 'decimalConstantExpr', 'doubleConstantExpr')"/>
      <xsl:when test="$name eq 'contextItemExpr'">
        <xsl:for-each select="$ctx"><v p="{.}"/></xsl:for-each>
        <xsl:sequence select="xfc:reads-of($ctx, deep-equal($ctx, $origin), 'context')"/>
      </xsl:when>
      <xsl:when test="$name eq 'filterExpr'">
        <xsl:sequence select="xfc:walk($e/*[1], $ctx, $origin, $vars, $instances)"/>
      </xsl:when>
      <xsl:when test="$name eq 'varRef'">
        <xsl:variable name="v" select="normalize-space($e/xqx:name)"/>
        <xsl:choose>
          <xsl:when test="map:contains($vars, $v)">
            <xsl:for-each select="$vars($v)"><v p="{.}"/></xsl:for-each>
          </xsl:when>
          <xsl:otherwise><d why="variable ${$v}"/></xsl:otherwise>
        </xsl:choose>
      </xsl:when>
      <xsl:when test="$name eq 'pathExpr'">
        <xsl:sequence select="xfc:walk-path($e, $ctx, $origin, $vars, $instances)"/>
      </xsl:when>
      <xsl:when test="$name eq 'functionCallExpr'">
        <xsl:sequence select="xfc:walk-call($e, $ctx, $origin, $vars, $instances)"/>
      </xsl:when>
      <xsl:when test="$name eq 'unionOp'">
        <xsl:sequence select="for $o in $e/(xqx:firstOperand | xqx:secondOperand)/*
                              return xfc:walk($o, $ctx, $origin, $vars, $instances)"/>
      </xsl:when>
      <xsl:when test="ends-with($name, 'Op')">
        <!-- arithmetic, comparison, logic: an atomic value; the operands'
             references -->
        <xsl:sequence select="xfc:consume(for $o in $e/(xqx:firstOperand | xqx:secondOperand | xqx:operand)/*
                                          return xfc:walk($o, $ctx, $origin, $vars, $instances))"/>
      </xsl:when>
      <xsl:when test="$name eq 'ifThenElseExpr'">
        <xsl:sequence select="xfc:consume(xfc:walk($e/xqx:ifClause/*, $ctx, $origin, $vars, $instances)),
                              for $o in $e/(xqx:thenClause | xqx:elseClause)/*
                              return xfc:walk($o, $ctx, $origin, $vars, $instances)"/>
      </xsl:when>
      <xsl:when test="$name eq 'sequenceExpr'">
        <xsl:sequence select="for $o in $e/* return xfc:walk($o, $ctx, $origin, $vars, $instances)"/>
      </xsl:when>
      <xsl:when test="$name eq 'flworExpr'">
        <xsl:sequence select="xfc:walk-flwor($e/*, $ctx, $origin, $vars, $instances)"/>
      </xsl:when>
      <xsl:otherwise><d why="{$name}"/></xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- A path expression, step by step: each step's result is a read
       (XForms 1.1 §7.3), its predicates walked from it, their values
       dropped. -->
  <xsl:function name="xfc:walk-path" as="element()*">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="ctx" as="xs:string*"/>
    <xsl:param name="origin" as="xs:string*"/>
    <xsl:param name="vars" as="map(*)"/>
    <xsl:param name="instances" as="element()*"/>
    <xsl:iterate select="$e/xqx:stepExpr">
      <xsl:param name="cur" as="xs:string*"
                 select="if ($e/xqx:rootExpr)
                         then distinct-values(for $p in $ctx return
                                if ($p eq '?') then '?' else concat(xfc:path-instance($p), '#'))
                         else $ctx"/>
      <xsl:param name="first" as="xs:boolean" select="not($e/xqx:rootExpr)"/>
      <xsl:on-completion>
        <xsl:for-each select="$cur[. ne '?']"><v p="{.}"/></xsl:for-each>
      </xsl:on-completion>
      <xsl:variable name="step" select="."/>
      <xsl:variable name="out" as="element()*">
        <xsl:choose>
          <xsl:when test="$step/xqx:filterExpr">
            <xsl:sequence select="xfc:walk($step/xqx:filterExpr, $cur, $origin, $vars, $instances)"/>
          </xsl:when>
          <xsl:otherwise>
            <xsl:variable name="axis" select="normalize-space($step/xqx:xpathAxis)"/>
            <xsl:variable name="next" select="xfc:apply-axis($cur, $axis,
                                                xfc:step-name($step/*[not(self::xqx:xpathAxis or self::xqx:predicates)][1]))"/>
            <xsl:for-each select="$next[. ne '?']"><v p="{.}"/></xsl:for-each>
            <xsl:sequence select="xfc:reads-of($next, $first and $axis eq 'self' and deep-equal($cur, $origin),
                                               concat('axis ', $axis))"/>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:variable>
      <xsl:variable name="values" select="distinct-values($out/self::v/@p)"/>
      <xsl:sequence select="$out[not(self::v)]"/>
      <!-- An axis step's predicates are the children of ONE xqx:predicates;
           a filter expression's ((p)[q], $v[q], f()[q], .[q]) are sibling
           xqx:predicate elements after the xqx:filterExpr, one each, and
           a lookup (?k) stands among them as an xqx:lookup — XQueryX 3.1's
           stepExpr. Each predicate is walked as an axis step's is; any
           other postfix is the floor: a lookup's key need not be a path,
           and what follows it is not the base's nodes. -->
      <xsl:for-each select="$step/xqx:filterExpr/following-sibling::*[not(self::xqx:predicate)]">
        <d why="{local-name(.)}"/>
      </xsl:for-each>
      <xsl:for-each select="$step/(xqx:predicates/* | xqx:predicate/*)">
        <xsl:sequence select="xfc:consume(xfc:walk(., $values, $origin, $vars, $instances))"/>
      </xsl:for-each>
      <xsl:next-iteration>
        <xsl:with-param name="cur" select="if (empty($values) and $out/self::d) then '?' else $values"/>
        <xsl:with-param name="first" select="false()"/>
      </xsl:next-iteration>
    </xsl:iterate>
  </xsl:function>

  <!-- A function call. instance(), current() and context() return known
       nodes; index() references a repeat index; id() resolves at run time;
       any other function's arguments are walked and its value taken as
       atomic. -->
  <xsl:function name="xfc:walk-call" as="element()*">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="ctx" as="xs:string*"/>
    <xsl:param name="origin" as="xs:string*"/>
    <xsl:param name="vars" as="map(*)"/>
    <xsl:param name="instances" as="element()*"/>
    <xsl:variable name="f" select="normalize-space($e/xqx:functionName)"/>
    <xsl:variable name="args" select="$e/xqx:arguments/*"/>
    <xsl:variable name="arg-reads" select="xfc:consume(for $a in $args return xfc:walk($a, $ctx, $origin, $vars, $instances))"/>
    <xsl:choose>
      <xsl:when test="$f eq 'instance'">
        <xsl:variable name="i" select="if (empty($args)) then $instances[@default = 'true']
                                       else if ($args[1]/self::xqx:stringConstantExpr)
                                       then $instances[@id = string($args[1]/xqx:value)] else ()"/>
        <xsl:choose>
          <xsl:when test="$i">
            <v p="{$i/@root}"/>
            <r p="{$i/@root}"/>
          </xsl:when>
          <xsl:otherwise><d why="instance()"/></xsl:otherwise>
        </xsl:choose>
      </xsl:when>
      <xsl:when test="$f = ('current', 'context')">
        <xsl:for-each select="$origin"><v p="{.}"/></xsl:for-each>
        <xsl:sequence select="xfc:reads-of($origin, true(), $f)"/>
      </xsl:when>
      <xsl:when test="$f eq 'index'">
        <xsl:choose>
          <xsl:when test="$args[1]/self::xqx:stringConstantExpr"><i repeat="{string($args[1]/xqx:value)}"/></xsl:when>
          <xsl:otherwise><d why="index()"/></xsl:otherwise>
        </xsl:choose>
      </xsl:when>
      <xsl:when test="$f eq 'id'">
        <xsl:sequence select="$arg-reads"/>
        <d why="id()"/>
      </xsl:when>
      <xsl:otherwise><xsl:sequence select="$arg-reads"/></xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- A FLWOR's clauses in order: for / let bind their variable to the
       paths of their expression; where and order by are read; return gives
       the value. -->
  <xsl:function name="xfc:walk-flwor" as="element()*">
    <xsl:param name="clauses" as="element()*"/>
    <xsl:param name="ctx" as="xs:string*"/>
    <xsl:param name="origin" as="xs:string*"/>
    <xsl:param name="vars" as="map(*)"/>
    <xsl:param name="instances" as="element()*"/>
    <xsl:variable name="c" select="$clauses[1]"/>
    <xsl:choose>
      <xsl:when test="empty($c)"/>
      <xsl:when test="$c/self::xqx:forClause or $c/self::xqx:letClause">
        <xsl:iterate select="$c/(xqx:forClauseItem | xqx:letClauseItem)">
          <xsl:param name="vs" as="map(*)" select="$vars"/>
          <xsl:on-completion>
            <xsl:sequence select="xfc:walk-flwor($clauses[position() gt 1], $ctx, $origin, $vs, $instances)"/>
          </xsl:on-completion>
          <xsl:variable name="out" select="xfc:walk((xqx:forExpr | xqx:letExpr)/*[1], $ctx, $origin, $vs, $instances)"/>
          <xsl:sequence select="$out[not(self::v)]"/>
          <xsl:next-iteration>
            <xsl:with-param name="vs"
                select="map:put($vs, normalize-space(xqx:typedVariableBinding/xqx:varName),
                                if ($out/self::d) then '?' else distinct-values($out/self::v/@p))"/>
          </xsl:next-iteration>
        </xsl:iterate>
      </xsl:when>
      <xsl:when test="$c/self::xqx:returnClause">
        <xsl:sequence select="xfc:walk($c/*[1], $ctx, $origin, $vars, $instances)"/>
      </xsl:when>
      <xsl:when test="$c/self::xqx:whereClause or $c/self::xqx:orderByClause">
        <!-- references only -->
        <xsl:sequence select="xfc:consume(for $o in ($c/self::xqx:whereClause/*[1], $c/xqx:orderBySpec/xqx:orderByExpr/*[1])
                                          return xfc:walk($o, $ctx, $origin, $vars, $instances)),
                              xfc:walk-flwor($clauses[position() gt 1], $ctx, $origin, $vars, $instances)"/>
      </xsl:when>
      <xsl:otherwise>
        <d why="{local-name($c)}"/>
        <xsl:sequence select="xfc:walk-flwor($clauses[position() gt 1], $ctx, $origin, $vars, $instances)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- EXPR's references from context CTX (origin = CTX), as the IR writes
       them: <read>, <index>, <dynamic>, each once. -->
  <xsl:function name="xfc:depend" as="element()*">
    <xsl:param name="expr" as="xs:string"/>
    <xsl:param name="scope" as="element()"/>
    <xsl:param name="ctx" as="xs:string*"/>
    <xsl:param name="instances" as="element()*"/>
    <xsl:variable name="module" select="xfc:module($expr, $scope)"/>
    <xsl:variable name="out" as="element()*"
                  select="if ($module)
                          then xfc:walk($module/xqx:mainModule/xqx:queryBody/*[1], $ctx, $ctx, map{}, $instances)
                          else ()"/>
    <xsl:if test="empty($module)"><dynamic why="unparsed"/></xsl:if>
    <xsl:for-each select="distinct-values($out/self::d/@why)"><dynamic why="{.}"/></xsl:for-each>
    <!-- a path read both as self and otherwise is read otherwise; a VALUE
         read is one the expression atomizes somewhere (<a>), or its own
         result (<v>: a calculate's string(), a property's boolean()) -->
    <xsl:variable name="atomized" select="distinct-values($out/(self::a | self::v)/@p)"/>
    <xsl:for-each select="distinct-values($out/self::r/@p)">
      <xsl:sort select="."/>
      <xsl:variable name="p" select="."/>
      <read p="{$p}">
        <xsl:if test="every $r in $out/self::r[@p = $p] satisfies $r/@self = 'true'">
          <xsl:attribute name="self" select="'true'"/>
        </xsl:if>
        <xsl:if test="$p = $atomized"><xsl:attribute name="value" select="'true'"/></xsl:if>
      </read>
    </xsl:for-each>
    <xsl:for-each select="distinct-values($out/self::i/@repeat)"><index repeat="{.}"/></xsl:for-each>
  </xsl:function>

  <!-- The node paths EXPR selects from CTX (a bind's nodeset), and `?' when
       it cannot be resolved statically. -->
  <xsl:function name="xfc:select-paths" as="xs:string*">
    <xsl:param name="expr" as="xs:string"/>
    <xsl:param name="scope" as="element()"/>
    <xsl:param name="ctx" as="xs:string*"/>
    <xsl:param name="instances" as="element()*"/>
    <xsl:variable name="module" select="xfc:module($expr, $scope)"/>
    <xsl:variable name="out" as="element()*"
                  select="if ($module)
                          then xfc:walk($module/xqx:mainModule/xqx:queryBody/*[1], $ctx, $ctx, map{}, $instances)
                          else ()"/>
    <xsl:sequence select="if (empty($module) or $out/self::d) then '?' else distinct-values($out/self::v/@p)"/>
  </xsl:function>

</xsl:stylesheet>
