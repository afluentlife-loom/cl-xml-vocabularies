<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/xsl/hash.xsl — THE COMPILED FORM'S HASHES (Q4 continued, X4d,
     2026-10-16). The design note's section 4.4: "form carries the profile,
     the compiler hash and the source hash"; its section 4.1: every output
     "is stamped with the compiler hash and the source form's hash", so a
     target can tell a stale compile — the source changed since, or the
     compiler did.

     THREE CHOICES, ONE SEAM EACH, so each can be changed alone:
       xfc:hash          THE ALGORITHM. XSLT 3.0's core has no hash
                         function (fn:hash is XPath 4.0's), and the value
                         must be the same on every processor that runs the
                         compiler, so it is written here in XPath arithmetic:
                         two polynomial hashes over the string's code points,
                         h' = (h × B + c) mod P with (B, P) = (1000003,
                         2147483647) and (65599, 2147483629), every
                         intermediate under 2^52, inside the 18 digits XPath
                         3.1 requires of xs:integer. NOT cryptographic: a
                         stale-compile detector. The value names its
                         algorithm ("xfc-poly31x2:…"), so a later choice
                         (SHA-256 by an extension function, say) changes
                         the prefix and every stamp with it.
       xfc:canonical     WHAT COUNTS AS THE SAME SOURCE: the tree, not its
                         bytes — elements and attributes by expanded name,
                         attributes in name order, namespace declarations
                         (a prefix in an XPath expression means its URI),
                         text verbatim; comments and processing
                         instructions are left out (they change no compiled
                         form). So re-serializing a form, reordering its
                         attributes or editing a comment is not staleness;
                         any changed name, attribute, namespace or text is.
       xfc:compiler-hash WHAT THE COMPILER IS: the canonical form of every
                         stylesheet module of the compiler, xfc-compile.xsl
                         and what it includes, in include order, read beside
                         this module. A host that has already computed it
                         passes it as $compiler-hash (the Lisp door caches
                         it by the modules' contents, measured: computing it
                         is most of a small form's compile). -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <!-- The compiler hash, when the host has it already (see the header). -->
  <xsl:param name="compiler-hash" as="xs:string" select="''"/>

  <!-- THE ALGORITHM (see the header). -->
  <xsl:function name="xfc:hash" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:iterate select="string-to-codepoints($s)">
      <xsl:param name="h1" as="xs:integer" select="0"/>
      <xsl:param name="h2" as="xs:integer" select="0"/>
      <xsl:on-completion>
        <xsl:sequence select="concat('xfc-poly31x2:', format-integer($h1, '0000000000'), '-',
                                     format-integer($h2, '0000000000'))"/>
      </xsl:on-completion>
      <xsl:next-iteration>
        <xsl:with-param name="h1" select="($h1 * 1000003 + .) mod 2147483647"/>
        <xsl:with-param name="h2" select="($h2 * 65599 + .) mod 2147483629"/>
      </xsl:next-iteration>
    </xsl:iterate>
  </xsl:function>

  <xsl:function name="xfc:eqname" as="xs:string">
    <xsl:param name="n" as="node()"/>
    <xsl:sequence select="concat('Q{', namespace-uri($n), '}', local-name($n))"/>
  </xsl:function>

  <xsl:function name="xfc:escaped" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:sequence select="replace(replace(replace($s, '&amp;', '&amp;amp;'), '&lt;', '&amp;lt;'), '&quot;', '&amp;quot;')"/>
  </xsl:function>

  <!-- The namespace bindings E declares: those in scope on it and not, the
       same, on its parent element. -->
  <xsl:function name="xfc:declared-namespaces" as="xs:string*">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="parent" select="$e/parent::element()"/>
    <xsl:for-each select="in-scope-prefixes($e)[. ne 'xml']">
      <xsl:sort select="."/>
      <xsl:variable name="uri" select="string(namespace-uri-for-prefix(., $e))"/>
      <!-- if-then-else, not `or': the order of a logical expression's
           operands is the implementation's (graph.xsl's xfc:steps-match;
           measured again 2026-10-16: XPTY0004 from the parent-less side) -->
      <xsl:if test="if (empty($parent)) then true() else string(namespace-uri-for-prefix(., $parent)) ne $uri">
        <xsl:sequence select="concat(' xmlns:', ., '=&quot;', xfc:escaped($uri), '&quot;')"/>
      </xsl:if>
    </xsl:for-each>
  </xsl:function>

  <!-- WHAT COUNTS AS THE SAME SOURCE (see the header). -->
  <xsl:function name="xfc:canonical" as="xs:string">
    <xsl:param name="n" as="node()"/>
    <xsl:choose>
      <xsl:when test="$n instance of document-node()">
        <xsl:sequence select="string-join($n/node() ! xfc:canonical(.), '')"/>
      </xsl:when>
      <xsl:when test="$n instance of element()">
        <xsl:variable name="attributes" as="xs:string*">
          <xsl:for-each select="$n/@*">
            <xsl:sort select="xfc:eqname(.)"/>
            <xsl:sequence select="concat(' ', xfc:eqname(.), '=&quot;', xfc:escaped(string(.)), '&quot;')"/>
          </xsl:for-each>
        </xsl:variable>
        <xsl:sequence select="concat('&lt;', xfc:eqname($n), string-join(xfc:declared-namespaces($n), ''),
                                     string-join($attributes, ''), '&gt;',
                                     string-join($n/node() ! xfc:canonical(.), ''), '&lt;/&gt;')"/>
      </xsl:when>
      <xsl:when test="$n instance of text()"><xsl:sequence select="xfc:escaped(string($n))"/></xsl:when>
      <xsl:otherwise><xsl:sequence select="''"/></xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- The source hash of the form FORM. -->
  <xsl:function name="xfc:source-hash" as="xs:string">
    <xsl:param name="form" as="node()"/>
    <xsl:sequence select="xfc:hash(xfc:canonical(root($form)))"/>
  </xsl:function>

  <!-- The compiler's modules: MODULE and, depth first, the modules it
       includes or imports, each once. -->
  <xsl:function name="xfc:modules" as="document-node()*">
    <xsl:param name="module" as="document-node()"/>
    <xsl:param name="seen" as="xs:string*"/>
    <xsl:sequence select="$module"/>
    <xsl:iterate select="$module/*/(Q{http://www.w3.org/1999/XSL/Transform}include
                                   | Q{http://www.w3.org/1999/XSL/Transform}import)/@href">
      <xsl:param name="done" as="xs:string*" select="($seen, document-uri($module))"/>
      <xsl:variable name="uri" select="string(resolve-uri(., base-uri($module)))"/>
      <xsl:choose>
        <xsl:when test="$uri = $done"><xsl:next-iteration><xsl:with-param name="done" select="$done"/></xsl:next-iteration></xsl:when>
        <xsl:otherwise>
          <xsl:variable name="these" select="xfc:modules(doc($uri), $done)"/>
          <xsl:sequence select="$these"/>
          <xsl:next-iteration><xsl:with-param name="done" select="($done, $these ! document-uri(.))"/></xsl:next-iteration>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:iterate>
  </xsl:function>

  <!-- WHAT THE COMPILER IS (see the header). -->
  <xsl:function name="xfc:compiler-hash" as="xs:string">
    <xsl:sequence select="if ($compiler-hash ne '') then $compiler-hash
                          else xfc:hash(string-join(
                                 xfc:modules(doc(resolve-uri('xfc-compile.xsl', static-base-uri())), ())
                                 ! xfc:canonical(.), ''))"/>
  </xsl:function>

</xsl:stylesheet>
