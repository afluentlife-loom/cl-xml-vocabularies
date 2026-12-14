<?xml version="1.0" encoding="UTF-8"?>
<!-- map-to-lisp.xsl — a subsystem map (map.rnc 0.3), in XSLT's words, expressed in Common Lisp's
     (decision of 2026-12-12: "Should be a simple transform to express the same concepts in a different
     domain with different terms").

     It is a DICTIONARY and nothing more: $terms holds one entry per word of the map's
     vocabulary, and every template looks its words up (LISP-TERM). No template tests anything
     but the word itself. A word with no Common Lisp term is written as "no term" and listed in
     the glossary with the nearest thing, so a reader sees where the two domains part.

     Run by the engine (perception-check:map-to-lisp, tools/perception/check-map.lisp). -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:m="urn:cl-xml-vocabularies:subsystem-map"
    xmlns:t="urn:cl-xml-vocabularies:subsystem-map:terms"
    xmlns:f="urn:cl-xml-vocabularies:subsystem-map:functions"
    xmlns="urn:cl-xml-vocabularies:subsystem-map:common-lisp"
    exclude-result-prefixes="#all">
  <xsl:output method="xml" indent="yes"/>

  <!-- concept: the map's attribute or element; word: its value; lisp: Common Lisp's term, empty
       for none; nearest: what comes closest when there is none -->
  <xsl:variable name="terms">
    <t:term concept="subsystem" word="subsystem" lisp="package"/>
    <t:term concept="door" word="door" lisp="a function named by an external symbol"/>
    <t:term concept="visibility" word="public" lisp="external symbol (EXPORT)"/>
    <t:term concept="visibility" word="private" lisp="internal symbol"/>
    <t:term concept="visibility" word="final" lisp="" nearest="a locked package (SBCL's SB-EXT:LOCK-PACKAGE), outside the standard; the standard locks only COMMON-LISP itself"/>
    <t:term concept="visibility" word="abstract" lisp="a special proclaimed with no global value (DEFVAR with no initial value): declared here, its value supplied by whoever binds it"/>
    <t:term concept="visibility" word="overrides" lisp="" nearest="a method on another package's generic function (DEFMETHOD), or (SETF SYMBOL-VALUE) of another package's special: the act exists, with no word saying whose hook it fills"/>
    <t:term concept="visibility" word="hidden" lisp="an uninterned symbol (UNINTERN): it exists, and no name reaches it"/>
    <t:term concept="budget" word="tight" lisp="a declaimed commitment (DECLAIM FTYPE, INLINE): callers compile against it"/>
    <t:term concept="budget" word="generous" lisp="undeclared (NOTINLINE): callers look the function up at each call"/>
    <t:term concept="orientation" word="autic" lisp="" nearest="an internal symbol says who may NAME it, not whose interest it serves"/>
    <t:term concept="orientation" word="alloic" lisp="" nearest="EXPORT says others may call it, not that they rely on it"/>
    <t:term concept="direction" word="gives" lisp="" nearest="none: the language records names, not who relies on whom"/>
    <t:term concept="direction" word="takes" lisp="" nearest="a free reference to another package's special, which says nothing of who sets it"/>
    <t:term concept="stable" word="stable" lisp="" nearest="none: callers' history is outside the language"/>
    <t:term concept="promise" word="candidate" lisp="" nearest="none: a decision made outside the code"/>
    <t:term concept="ownership" word="owned" lisp="" nearest="the symbol's home package says where it lives, not who binds or sets it"/>
    <t:term concept="ownership" word="handed-in" lisp="" nearest="a special whose home package is another package (SYMBOL-PACKAGE), which says nothing of its binders"/>
    <t:term concept="level" word="step" lisp="" nearest="none: the standard has no unit of evaluation"/>
    <t:term concept="level" word="window" lisp="" nearest="none"/>
    <t:term concept="level" word="evaluation" lisp="dynamic extent: a LET binding of a special variable"/>
    <t:term concept="level" word="compilation" lisp="compile time (EVAL-WHEN :COMPILE-TOPLEVEL; COMPILE called at run time)"/>
    <t:term concept="level" word="collection" lisp="" nearest="none: garbage collection is outside the standard (SBCL's *AFTER-GC-HOOKS*)"/>
    <t:term concept="level" word="image" lisp="load time and the global environment: DEFVAR's global value, LOAD-TIME-VALUE"/>
    <t:term concept="level" word="build" lisp="COMPILE-FILE time: DEFCONSTANT, DECLAIM, DEFSTRUCT"/>
    <t:term concept="level" word="landing" lisp="" nearest="none: outside the language"/>
    <t:term concept="level" word="trajectory" lisp="" nearest="none: outside the language"/>
    <t:term concept="level" word="design" lisp="" nearest="none: outside the language"/>
    <t:term concept="reference" word="read" lisp="a special variable, read at each use"/>
    <t:term concept="reference" word="folded" lisp="a constant (DEFCONSTANT), which a compiler may fold into its callers"/>
    <t:term concept="promised" word="promised" lisp="" nearest="none: a decision made outside the code"/>
    <t:term concept="reorganisation" word="reorganisation" lisp="redefinition in a running image (DEFUN again; a class redefined, its instances updated)"/>
  </xsl:variable>

  <xsl:key name="term" match="t:term" use="@concept || ' ' || @word"/>

  <xsl:function name="f:lisp-term" as="xs:string">
    <xsl:param name="concept" as="xs:string"/>
    <xsl:param name="word" as="xs:string?"/>
    <xsl:sequence select="(key('term', $concept || ' ' || $word, $terms)/@lisp[. != ''], 'no term')[1]"/>
  </xsl:function>

  <xsl:template match="/m:map">
    <package-map subsystem="{m:subsystem/@name}" engine="{@engine}">
      <glossary>
        <xsl:for-each select="$terms/t:term">
          <term concept="{@concept}" xslt="{@word}" lisp="{(@lisp[. != ''], 'no term')[1]}">
            <xsl:if test="@nearest"><xsl:attribute name="nearest" select="@nearest"/></xsl:if>
          </term>
        </xsl:for-each>
      </glossary>
      <levels>
        <xsl:apply-templates select="m:levels/m:level"/>
      </levels>
      <package name="{m:subsystem/@name}" lisp="{f:lisp-term('subsystem', 'subsystem')}" home="{m:subsystem/@home}">
        <xsl:apply-templates select="m:subsystem/(m:door, m:special)"/>
      </package>
    </package-map>
  </xsl:template>

  <xsl:template match="m:level">
    <level xslt="{@name}" lisp="{f:lisp-term('level', @name)}" cycle="{@cycle}"/>
  </xsl:template>

  <xsl:template match="m:door">
    <symbol name="{@name}" status="{f:lisp-term('visibility', @visibility)}"
            commitment="{f:lisp-term('budget', @budget)}" orientation="{f:lisp-term('orientation', @orientation)}">
      <xsl:for-each select="@stable"><xsl:attribute name="stable" select="f:lisp-term('stable', 'stable')"/></xsl:for-each>
      <xsl:for-each select="@promise"><xsl:attribute name="promise" select="f:lisp-term('promise', .)"/></xsl:for-each>
    </symbol>
  </xsl:template>

  <xsl:template match="m:special">
    <special name="{@name}" ownership="{f:lisp-term('ownership', @ownership)}">
      <xsl:for-each select="@level"><xsl:attribute name="set" select="f:lisp-term('level', .)"/></xsl:for-each>
      <xsl:for-each select="@also"><xsl:attribute name="also" select="f:lisp-term('level', .)"/></xsl:for-each>
      <xsl:for-each select="@visibility"><xsl:attribute name="declared" select="f:lisp-term('visibility', .)"/></xsl:for-each>
      <xsl:for-each select="@orientation"><xsl:attribute name="orientation" select="f:lisp-term('orientation', .)"/></xsl:for-each>
    </special>
  </xsl:template>
</xsl:stylesheet>
