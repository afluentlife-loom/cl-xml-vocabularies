<?xml version="1.0" encoding="UTF-8"?>
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:fs="urn:x-cl-xml-vocabularies:fn-signatures"
    xpath-default-namespace="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="xs fs"
    version="3.0">

  <!-- tools/fn-signatures-40.xsl — the F&O 4.0 function signature
       table, read out of the specification's own markup.

       THE SIBLING OF tools/fn-signatures.xsl, NOT A PARAMETERISATION
       OF IT. That file reads F&O 3.1; this one reads F&O 4.0. They are
       two files because the markup convention changed in four ways, and
       three of the four are SILENT under the other file's selects. Read
       fn-signatures.xsl's header first: its three measured ways to lose
       rows still apply, and its discipline — assert over the variables
       the row is built from, never over a re-derived operand — is the
       reason the changes below were caught rather than absorbed.

       WHAT CHANGED, measured 2026-09-20 over the 15 Sep 2026 draft.

       (1) A SIGNATURE IS A TABLE, NOT A RUN OF SIBLING CODES. 3.1
       writes <div class="proto"> with <code class="arg"> and <code
       class="type"> as siblings in document order, and the consumer
       pairs them by position. 4.0 writes <div class="proto"><table
       class="proto"> with ONE ROW PER ARGUMENT: tr[@class='name'],
       tr[@class='arg']*, tr[@class='return-type']. The pairing is
       structural, so the position-alignment defect that 3.1's
       assertion (3) exists to catch cannot arise here — a type belongs
       to the row it is in.

       772 proto-classed elements, 386 outermost + 386 nested: every
       table is wrapped in its own div, as the 91 long signatures were
       in 3.1. The outermost walk and the closure assertion carry over
       unchanged.

       (2) THERE IS NO class="arg", AND THIS ONE IS LOUD. 4.0 marks the
       parameter name as an unclassed <code>. Running fn-signatures.xsl
       on F&O 4.0 therefore finds ZERO arguments and N types, and its
       count($args) != count($types) assertion terminates on the first
       signature: "fn-31 emitted 0 argument(s) but 2 type(s) for
       array:append". Measured, not assumed — that is the one change of
       the four the older file catches, and it catches it because the
       assertion was written over the emission's own operands.

       (3) THE DECLARED TYPE IS NOT ALWAYS class="type". 607 of the 609
       argument rows carry <code class="type">; the two that do not are
       fn:build-uri's $parts (fn:uri-structure-record) and
       fn:build-dateTime's $value (fn:dateTime-record?) — arguments
       whose type is a NAMED RECORD TYPE, which 4.0 leaves unclassed in
       argument position (in return position it classes them
       return-type-ref, 8 of those). A class="type" select therefore
       under-counts by two, and an under-count of types against
       arguments is the misalignment 3.1's assertion (3) calls the one
       defect a signature table must never have.

       So the type is read from the ROW'S RT SPAN instead, which all
       609 argument rows and all 386 return rows carry:

         <td><code>$start</code></td>
         <td><span class="rt"><code class="as">as </code>
                              <code class="type">xs:integer?</code></span>
             <code class="arg-note"> (:default-on-empty:)</code>
             <code class="assign"> := </code><code>0</code>,</td>

       fs:declared-type takes the span's content MINUS its class="as"
       child. The note, the := and the default value are siblings of
       the span, not children, so they are excluded structurally rather
       than by pattern.

       ONE TRAILING COMMA, AND IT IS WHY THE RULE IS CROSS-CHECKED.
       The separating comma after a non-final argument is sometimes
       inside the rt span and sometimes outside it: 213 of the 607
       comparable rows differ between the two derivations before the
       comma is stripped, and ZERO after. fs:declared-type strips one
       trailing comma, and CLOSURE (4) below asserts the two
       derivations agree on every row that has both — so the looser
       rule stays honest if the markup moves again. A type of
       "xs:integer?," would corrupt every non-final argument silently.

       (4) OPTIONAL PARAMETERS, WHICH THE 3.1 ROW SHAPE CANNOT HOLD.
       4.0 declares default values: 196 class="assign" markers over 171
       of the 386 signatures (44%). fn:slice declares four arguments,
       three with defaults, and is therefore callable at arity 1 to 4.
       ARITY IS A RANGE IN 4.0, so this table emits declared arity AND
       minimum arity, and per argument a default flag, the
       (:default-on-empty:) note (87 of them), and the default
       expression verbatim.

       Minimum arity is only meaningful if defaults are contiguous from
       the right. They are, in all 386 — asserted as CLOSURE (5), not
       assumed, because a single interior default would make every
       min-arity after it a lie.

       (5) THE CONTEXT-ITEM COLUMN IS GONE, REPLACED BY A MEASUREMENT.
       fn-signatures.xsl's header records two wrong tests for "this
       argument defaults to the context item" and settles on a verbatim
       sentence — "If the context item is not a node, type error
       [err:XPTY0004]." — carried by exactly 15 sections of F&O 3.1.
       THAT SENTENCE OCCURS ZERO TIMES IN F&O 4.0 (the terminology is
       now "context value", 84 occurrences). Carrying the test over
       would have emitted NIL for every function: an under-count, which
       in that column means a refusal silently not made — the precise
       failure its author describes.

       It is not needed. 4.0 declares the defaulting IN THE SIGNATURE:
       75 argument rows have the default expression `.`, over exactly
       the fifteen sections the 3.1 sentence found (fn:node-name,
       fn:nilled, fn:base-uri, fn:document-uri, fn:name, fn:local-name,
       fn:namespace-uri, fn:lang, fn:root, fn:path, fn:has-children,
       fn:id, fn:element-with-id, fn:idref, fn:generate-id) plus
       fn:number, fn:string, fn:data, fn:siblings, fn:location, the
       fn:j* accessors, fn:error and the xs: constructors. And the five
       the 3.1 proxy got WRONG are distinguished by the same read:
       fn:string-length and fn:normalize-space declare their default as
       `fn:string(.)` / `string(.)`, not `.`, which is exactly the
       correction that file records making by hand. The prose proxy
       becomes a declaration.

       NOTHING IS FILTERED, as in 3.1, and the prefix is carried so the
       consumer can. 386 protos are 239 fn:, 50 xs:, 32 array:, 30 op:,
       18 math:, 15 map:, 2 eg:. Three rows are the NOTATION being
       explained rather than functions (fn:function-name with a literal
       `parameter-type`), and one of those carries the document's only
       `$...`. Deciding any of that here would be this stylesheet
       exporting its judgment as the document's.

       ROW SHAPE

         (PREFIX LOCAL-NAME DECLARED-ARITY MIN-ARITY VARARGS-P
          RETURN-TYPE SECTION-ID (ARG ...))

       where each ARG is

         (DECLARED-TYPE DEFAULT-P DEFAULT-ON-EMPTY-P DEFAULT-EXPR NAME)

       and DEFAULT-EXPR is NIL when the argument is required. NAME is
       the parameter's name, the row's first cell (<td><code>$start
       </code></td>) without its `$' - added 2026-10-12 for keyword
       arguments, which XPath 4.0 4.6.1.2 matches `by comparing the
       keyword used in FC with the paramater name declared in FD'. Every
       one of the 609 argument rows has one (asserted below). It is NOT
       the 3.1 shape: 4.0 cannot be written in it (see (4)), and a
       column that silently means something different in two tables is
       worse than two shapes.

       RUNS ON THE SEMANTIC DOCUMENT (specs/to-semantic-xhtml.xsl),
       which is what puts a section's id on the section — the same
       requirement, and the same reason, as the 3.1 stylesheet. -->

  <xsl:output method="text" encoding="UTF-8"/>
  <xsl:param name="spec-key" as="xs:string" select="'fn-40'"/>

  <xsl:variable name="nl" select="'&#10;'"/>

  <xsl:function name="fs:lisp-string" as="xs:string">
    <xsl:param name="v" as="xs:string"/>
    <xsl:sequence select="concat('&quot;',
        replace(replace($v, '\\', '\\\\'), '&quot;', '\\&quot;'), '&quot;')"/>
  </xsl:function>

  <!-- Tokenized class membership. Never `@class = $c`: 4.0 keeps 3.1's
       multi-valued presentation tokens AND adds a semantic one,
       tr[@class='name return-type'] — the 16 zero-arity signatures
       that fit on a single row. An equality test on 'return-type'
       loses all sixteen return types. -->
  <xsl:function name="fs:cls" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="c" as="xs:string"/>
    <xsl:sequence select="$c = tokenize(normalize-space(string($e/@class)), ' ')"/>
  </xsl:function>

  <xsl:function name="fs:squeeze" as="xs:string">
    <xsl:param name="v" as="xs:string"/>
    <xsl:sequence select="normalize-space(translate($v, '&#160;', ' '))"/>
  </xsl:function>

  <!-- The declared type of an argument row or a return row: the rt
       span's content minus its class="as" child, with at most one
       trailing comma removed. See (3). -->
  <xsl:function name="fs:declared-type" as="xs:string">
    <xsl:param name="row" as="element()"/>
    <xsl:variable name="span" select="$row/descendant::span[fs:cls(., 'rt')][1]"/>
    <xsl:sequence select="replace(
        fs:squeeze(string-join($span/node()[not(self::code[fs:cls(., 'as')])], '')),
        ',$', '')"/>
  </xsl:function>

  <xsl:function name="fs:default-expr" as="xs:string">
    <xsl:param name="row" as="element()"/>
    <xsl:sequence select="fs:squeeze(string(
        $row/descendant::code[fs:cls(., 'assign')][1]/following-sibling::code[1]))"/>
  </xsl:function>

  <xsl:function name="fs:section" as="xs:string">
    <xsl:param name="n" as="node()?"/>
    <xsl:sequence
        select="string($n/ancestor::*[(self::section or self::body) and @id][1]/@id)"/>
  </xsl:function>

  <!-- The parameter's name: the argument row's FIRST cell, `$name',
       without the `$'. A row whose first cell is not a `$name' terminates
       the run: a keyword argument bound against a guessed name would be
       a wrong answer, not a missing one. -->
  <xsl:function name="fs:param-name" as="xs:string">
    <xsl:param name="row" as="element()"/>
    <xsl:variable name="cell" select="normalize-space(($row/td)[1])"/>
    <xsl:if test="not(matches($cell, '^\$[^\s$,]+$'))">
      <xsl:message terminate="yes"
          select="concat('fn-40: an argument row whose first cell is not a $name: ', $cell)"/>
    </xsl:if>
    <xsl:sequence select="substring($cell, 2)"/>
  </xsl:function>

  <xsl:template match="/">
    <xsl:variable name="tagged" select="//*[fs:cls(., 'proto')]"/>
    <xsl:variable name="protos"
        select="$tagged[not(ancestor::*[fs:cls(., 'proto')])]"/>
    <xsl:variable name="nested"
        select="$tagged[ancestor::*[fs:cls(., 'proto')]]"/>

    <!-- CLOSURE (1), inherited from 3.1: every proto-classed element is
         either an outermost signature or nested inside one. A third
         kind would quietly cover part of the document, which reads
         exactly like covering all of it. -->
    <xsl:if test="count($protos) + count($nested) != count($tagged)">
      <xsl:message terminate="yes"
        select="concat('fn-signatures-40: ', $spec-key, ' has ', count($tagged),
                       ' proto-classed elements but ', count($protos), ' outermost + ',
                       count($nested), ' nested — the partition does not close.')"/>
    </xsl:if>

    <!-- CLOSURE (4): the two independent derivations of a declared type
         agree wherever both exist. 607 of 609 argument rows carry
         class="type"; this holds fs:declared-type — the looser rule the
         other two force — to it on every one of them. If the comma
         convention moves again, this fires instead of shipping a table
         of types with punctuation in them. -->
    <xsl:variable name="arg-rows"
        select="$protos/descendant::tr[fs:cls(., 'arg')]"/>
    <xsl:variable name="disagreeing"
        select="$arg-rows[count(descendant::code[fs:cls(., 'type')]) eq 1]
                         [fs:declared-type(.) ne fs:squeeze(string(descendant::code[fs:cls(., 'type')][1]))]"/>
    <xsl:if test="exists($disagreeing)">
      <xsl:message terminate="yes"
        select="concat('fn-signatures-40: ', $spec-key, ' — ', count($disagreeing),
                       ' argument row(s) where the rt-span type and the class=&quot;type&quot; type ',
                       'disagree, first: [', fs:declared-type($disagreeing[1]), '] vs [',
                       fs:squeeze(string($disagreeing[1]/descendant::code[fs:cls(., 'type')][1])),
                       '] in ', normalize-space($disagreeing[1]))"/>
    </xsl:if>

    <xsl:value-of select="concat('  (:', $spec-key, $nl)"/>
    <xsl:value-of select="concat('   ;; ', count($protos), ' signatures; ',
                                 count(distinct-values(
                                   $protos/descendant::code[fs:cls(., 'function')][1]/string())),
                                 ' distinct names; ',
                                 count($protos[descendant::code[fs:cls(., 'assign')]]),
                                 ' with optional parameters.', $nl)"/>

    <xsl:for-each select="$protos">
      <xsl:sort select="string(descendant::code[fs:cls(., 'function')][1])"/>
      <xsl:sort select="count(descendant::tr[fs:cls(., 'arg')])"/>

      <xsl:variable name="qname"
          select="fs:squeeze(string(descendant::code[fs:cls(., 'function')][1]))"/>
      <xsl:variable name="args" select="descendant::tr[fs:cls(., 'arg')]"/>
      <xsl:variable name="ret-row"
          select="descendant::tr[fs:cls(., 'return-type')]"/>
      <xsl:variable name="defaulted"
          select="$args[descendant::code[fs:cls(., 'assign')]]"/>

      <!-- CLOSURE (2), inherited: a signature with no function name is
           the descendant-vs-child defect, and it emits a row that looks
           like every other one. -->
      <xsl:if test="$qname = ''">
        <xsl:message terminate="yes"
          select="concat('fn-signatures-40: ', $spec-key,
                         ' emitted a signature with no function name — ',
                         normalize-space(.))"/>
      </xsl:if>

      <!-- CLOSURE (3): exactly one return row, and every row this
           emits a type from has the rt span fs:declared-type reads.
           386/386 and 609/609 as measured; without this the function
           would return '' and a missing return type is not visibly
           different from xs:anyType. -->
      <xsl:if test="count($ret-row) ne 1">
        <xsl:message terminate="yes"
          select="concat('fn-signatures-40: ', $spec-key, ' — ', $qname, ' has ',
                         count($ret-row), ' return-type rows, expected 1.')"/>
      </xsl:if>
      <xsl:variable name="span-less"
          select="($args, $ret-row)[not(descendant::span[fs:cls(., 'rt')])]"/>
      <xsl:if test="exists($span-less)">
        <xsl:message terminate="yes"
          select="concat('fn-signatures-40: ', $spec-key, ' — ', $qname, ' has ',
                         count($span-less), ' row(s) with no rt span; the declared type ',
                         'cannot be read from them.')"/>
      </xsl:if>

      <!-- CLOSURE (5): defaults are contiguous from the right, so
           min-arity = declared - defaulted is a fact and not an
           average. One interior default and every min-arity after it
           is wrong, while the table still looks complete. -->
      <xsl:if test="exists($defaulted)
                    and count($args) - count($defaulted) + 1 ne
                        (for $i in 1 to count($args)
                         return if (exists($args[$i]/descendant::code[fs:cls(., 'assign')]))
                                then $i else ())[1]">
        <xsl:message terminate="yes"
          select="concat('fn-signatures-40: ', $spec-key, ' — ', $qname,
                         ' declares ', count($args), ' arguments of which ',
                         count($defaulted), ' have defaults, but they are not ',
                         'contiguous from the right; min-arity would be a fiction.')"/>
      </xsl:if>

      <xsl:value-of select="concat(
        '   (', fs:lisp-string(substring-before(concat($qname, ':'), ':')),
        ' ', fs:lisp-string(substring-after($qname, ':')),
        ' ', count($args),
        ' ', count($args) - count($defaulted),
        ' ', (if (exists($args[contains(normalize-space(string(.)), '$...')]))
              then 'T' else 'NIL'),
        ' ', fs:lisp-string(fs:declared-type($ret-row)),
        ' ', fs:lisp-string(fs:section(.)),
        ' (',
        string-join(
          for $a in $args return
            concat('(', fs:lisp-string(fs:declared-type($a)),
                   ' ', (if (exists($a/descendant::code[fs:cls(., 'assign')]))
                         then 'T' else 'NIL'),
                   ' ', (if ($a/descendant::code[fs:cls(., 'arg-note')]
                               [contains(string(.), 'default-on-empty')])
                         then 'T' else 'NIL'),
                   ' ', (if (exists($a/descendant::code[fs:cls(., 'assign')]))
                         then fs:lisp-string(fs:default-expr($a)) else 'NIL'),
                   ' ', fs:lisp-string(fs:param-name($a)),
                   ')'),
          ' '),
        '))', $nl)"/>
    </xsl:for-each>

    <xsl:value-of select="concat('   )', $nl)"/>
  </xsl:template>

</xsl:stylesheet>
