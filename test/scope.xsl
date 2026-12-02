<xsl:stylesheet version="3.0"
  xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
  xmlns:xqx="http://www.w3.org/2005/XQueryX"
  xmlns:xs="http://www.w3.org/2001/XMLSchema">
  <xsl:output method="text"/>

  <!-- ================================================================
       scope.xsl — in-scope variables at every varRef, computed as a
       MOTIONLESS accumulator over the XQueryX tree.

       This is the Lisp accessor (src/xquery/context-accessors.lisp)
       re-expressed in the vocabulary of its own subject. The two are
       differentially checked against each other over the corpus; see
       the arc entry accumulator-scope-oracle-2026-08.

       THE VALUE SHAPE, and every part of it is load-bearing:

         "("   a SCOPE frame  — opened by flworExpr, quantifiedExpr,
               a typeswitch clause, functionDecl, inlineFunctionExpr,
               catchClause. Closed by popping to and including the
               last "(".
         "["   a BINDER frame — opened by one binding construct.
               Needed because `for $x at $p` binds TWO names and
               because binders NEST: at the end of the inner letExpr
               in `let $a := (let $b := 1 return $b)` the stack is
               [?a ?b], and "unmark the trailing run" would wrongly
               promote $a. Unmarking only what follows the last "["
               is exact.
         "?x"  a PENDING binding — bound, not yet visible, because we
               are still inside its own binding expression. This is
               XQuery's rule that `let $x := $x` refers to an OUTER
               $x, and it is the whole reason the accessor is not a
               trivial fold.
         "x"   a VISIBLE binding.

       MOTIONLESS, per XSLT 3.0 §18.2, which is what makes this
       admissible to a streaming executor:
         - every name is read from a TEXT NODE match, whose characters
           ARE its own event. string(.) on an ELEMENT at phase="start"
           would be consuming — the content has not arrived yet — and
           the tree executor cannot tell the difference, which is
           exactly why it is avoided here rather than left to a test.
         - no rule uses a reverse, descendant or following axis.
         - no rule selects off its matched node.
         - match patterns name ancestry, which is a test on the node's
           own position, not a traversal.
       ================================================================ -->

  <xsl:accumulator name="scope" as="xs:string*" initial-value="()">

    <!-- ==== SCOPE FRAMES ==== -->
    <!-- catchClause is NOT here: its own rule below opens the frame
         AND pushes the implicit names. Listing it here too would be
         dead under last-rule-wins — a shadowing trap, not a safety. -->
    <xsl:accumulator-rule match="xqx:flworExpr | xqx:quantifiedExpr
                               | xqx:typeswitchExprCaseClause
                               | xqx:typeswitchExprDefaultClause
                               | xqx:functionDecl | xqx:inlineFunctionExpr"
      phase="start" select="($value, '(')"/>
    <xsl:accumulator-rule match="xqx:flworExpr | xqx:quantifiedExpr
                               | xqx:typeswitchExprCaseClause
                               | xqx:typeswitchExprDefaultClause
                               | xqx:functionDecl | xqx:inlineFunctionExpr
                               | xqx:catchClause"
      phase="end"
      select="$value[position() lt index-of($value, '(')[last()]]"/>

    <!-- ==== BINDER FRAMES: opened per binding construct ==== -->
    <xsl:accumulator-rule match="xqx:letClauseItem | xqx:forClauseItem
                               | xqx:quantifiedExprInClause
                               | xqx:tumblingWindowClause
                               | xqx:slidingWindowClause
                               | xqx:groupingSpec"
      phase="start" select="($value, '[')"/>

    <!-- ==== PENDING PUSHES: name carried by a TEXT node ==== -->
    <xsl:accumulator-rule
      match="xqx:typedVariableBinding/xqx:varName/text()
           | xqx:forClauseItem/xqx:positionalVariableBinding/text()
           | xqx:groupingSpec/xqx:varName/text()"
      phase="start" select="($value, concat('?', string(.)))"/>

    <!-- ==== PROMOTION: at the END of the binding expression, unmark
         everything after the last binder frame and drop the frame.
         The four binding-expression spellings are per-binder, not a
         global convention — measured, and three of the five had no
         known-bad cell in the Lisp accessor until a review added
         them. ==== -->
    <xsl:accumulator-rule
      match="xqx:forExpr | xqx:letExpr | xqx:sourceExpr
           | xqx:bindingSequence | xqx:groupingSpec"
      phase="end"
      select="let $i := index-of($value, '[')[last()]
              return ($value[position() lt $i],
                      for $v in $value[position() gt $i]
                        return (if (starts-with($v, '?'))
                                then substring($v, 2) else $v))"/>

    <!-- ==== IMMEDIATE PUSHES: binders with NO binding expression,
         so the name is visible at once. typeswitch spells its binding
         <variableBinding> as element text (132 case + 25 default
         corpus occurrences, ZERO varName); window item variables are
         bound by the CONDITIONS, not the window clause; countClause
         spells its BINDING as a varRef. ==== -->
    <xsl:accumulator-rule
      match="xqx:typeswitchExprCaseClause/xqx:variableBinding/text()
           | xqx:typeswitchExprDefaultClause/xqx:variableBinding/text()
           | xqx:windowStartCondition/xqx:windowVars/xqx:currentItem/text()
           | xqx:windowStartCondition/xqx:windowVars/xqx:previousItem/text()
           | xqx:windowStartCondition/xqx:windowVars/xqx:nextItem/text()
           | xqx:windowStartCondition/xqx:windowVars/xqx:positionalVariableBinding/text()
           | xqx:windowEndCondition/xqx:windowVars/xqx:currentItem/text()
           | xqx:windowEndCondition/xqx:windowVars/xqx:previousItem/text()
           | xqx:windowEndCondition/xqx:windowVars/xqx:nextItem/text()
           | xqx:windowEndCondition/xqx:windowVars/xqx:positionalVariableBinding/text()
           | xqx:countClause/xqx:varRef/xqx:name/text()
           | xqx:param/xqx:varName/text()"
      phase="start" select="($value, string(.))"/>

    <!-- ==== catchClause binds seven err:* names with NO child to
         read: they are spelled nowhere in the tree. ==== -->
    <!-- BARE names, deliberately: the Lisp accessor is prefix-blind
         by declared convention (xqx:prefix is an attribute the txt
         reader strips), so a varRef to err:code carries the bare name
         "code". Pushing "err:code" here would disagree with the Lisp
         side on every err reference — measured against the binder
         table before this spelling was chosen. -->
    <xsl:accumulator-rule match="xqx:catchClause" phase="start"
      select="($value, '(', 'code', 'description', 'value',
               'module', 'line-number', 'column-number', 'additional')"/>
  </xsl:accumulator>

  <!-- ================================================================
       THE SECOND STREAM, and it is narrower than the scoping assumed.
       A module's prolog PRECEDES its queryBody in document order, so
       one pass already has every prolog variable by the time the body
       starts. The genuine forward-reference case is prolog-INTERNAL:
       `declare variable $a := $b;` where $b is declared later. Those
       references are reported kind="prolog-internal" and are the only
       ones a single stream cannot settle.
       ================================================================ -->
  <xsl:accumulator name="module-vars" as="xs:string*" initial-value="()">
    <xsl:accumulator-rule match="xqx:varDecl/xqx:varName/text()"
      phase="start" select="($value, string(.))"/>
  </xsl:accumulator>

  <xsl:template match="/">
    <xsl:for-each select="//xqx:varRef">
      <xsl:variable name="n" select="string(xqx:name)"/>
      <!-- accumulator-AFTER, not before: countClause spells its
           BINDING as a varRef, and the push fires on the name's TEXT
           event, inside the varRef element. At `before` the binding
           occurrence reads as unresolved; the Lisp accessor resolves
           it (a binder's children see its names). Inside an ordinary
           varRef no rule fires, so before = after everywhere except
           exactly this self-binding case — measured, cell 10. -->
      <xsl:variable name="lex"
        select="accumulator-after('scope')[not(starts-with(., '?'))
                                           and not(. = '(') and not(. = '[')]"/>
      <!-- accumulator-AFTER at the root: the COMPLETE module set,
           matching the Lisp accessor's module-wide prolog semantics
           (forward references between varDecls are legal). The
           consuming template is tree-side; only the accumulator rules
           carry the motionlessness obligation. In a streaming run
           this read is an end-of-stream join, which is what the
           second stream was always going to be. -->
      <xsl:variable name="mod" select="(/) ! accumulator-after('module-vars')"/>
      <xsl:value-of select="concat($n, '&#9;',
        (if ($n = $lex or $n = $mod) then 'resolved' else 'unresolved'),
        '&#9;',
        (if ($n = $lex) then 'lexical'
         else if ($n = $mod) then 'module'
         else if (accumulator-before('scope') = concat('?', $n)) then 'pending-shadow'
         else 'unbound'),
        '&#10;')"/>
    </xsl:for-each>
  </xsl:template>
</xsl:stylesheet>
