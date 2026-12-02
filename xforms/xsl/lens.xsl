<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/xsl/lens.xsl — THE LENS DOOR of the XForms compiler (Q4
     continued; XD1, 2026-10-17; the lens declared, XE1, 2026-10-17).

     The design note's §5.3: a bound node's value "is read and written
     through a ValueLens, chosen per bind by the compiler and named in the
     IR"; §4.4: bind carries "lens, the ValueLens name". The lenses are
     xml-text (plain XForms), cl-string and cl-symbol (the code-dom's atoms).
     "The lens is the only writer, so a target can never write the text any
     other way."

     HOW a lens is chosen was decided by David on 2026-10-17 ("what about an
     existing mechanism like processing-instruction? If not go b"): the
     AUTHOR declares it on the bind, as a foreign attribute in the
     compiler's namespace — xfc:lens="xml-text|cl-string|cl-symbol" — by
     XForms 1.1 §3.2.1 "Foreign attributes are allowed on all XForms
     elements", the route XML Events takes. (A processing instruction was
     rejected: positional, not attached to the bind, not schema-checkable,
     and carried into an instance's submission.) Absent, the lens is
     xml-text: what a plain XForms form means. The rule is:

       - the value, white space normalized, is one of $xfc:lenses, else the
         compile halts on xfc:lens-exception (the compiler's own exception,
         named as XForms names its fatal ones, XForms 1.1 §4.5; the attribute
         is in the compiler's namespace, so the compiler is its processor);
       - each bind's lens is its own: a nested bind does not inherit its
         parent's (it selects other nodes);
       - xfc:lens is meaningful on xf:bind ONLY. On any other element, except
         inside an instance's data (which is data, not markup), it is the
         same exception: a lens written where no bind reads it would
         otherwise be dropped in silence, and the author meant it.

     xfc:lens is the one reader of @xfc:lens on a bind and
     xfc:lens-placement the one reader anywhere else; normalize.xsl writes
     the answer as bind/@lens, and is the only writer of @lens. The guards
     are xforms/test/xd1-seams.lisp's and xforms/test/xe1-lens.lisp's. Were
     the decision to change (inferred from the instance, say), it changes
     inside xfc:lens alone. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <!-- compiled-form.rnc's three ValueLenses, and the one an undeclared bind
       gets. -->
  <xsl:variable name="xfc:lenses" as="xs:string+" select="('xml-text', 'cl-string', 'cl-symbol')"/>
  <xsl:variable name="xfc:default-lens" as="xs:string" select="'xml-text'"/>

  <!-- The compile halts: E's xfc:lens is not one the compiler can honour. -->
  <xsl:function name="xfc:lens-exception">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="why" as="xs:string"/>
    <xsl:sequence select="error(QName('urn:cl-xml-vocabularies:xforms-compiler', 'xfc:lens-exception'),
                                concat(name($e), ': ', $why, ' (XForms 1.1 §3.2.1, the design note''s §5.3)'))"/>
  </xsl:function>

  <!-- THE SEAM: the ValueLens BIND's node is read and written through — its
       declared xfc:lens, else xml-text. -->
  <xsl:function name="xfc:lens" as="xs:string">
    <xsl:param name="bind" as="element(xf:bind)"/>
    <xsl:variable name="declared" select="$bind/@xfc:lens ! normalize-space(.)"/>
    <xsl:sequence select="if (empty($declared)) then $xfc:default-lens
                          else if ($declared = $xfc:lenses) then $declared
                          else xfc:lens-exception($bind, concat('xfc:lens=&quot;', $bind/@xfc:lens,
                                                                '&quot; is none of ', string-join($xfc:lenses, ', ')))"/>
  </xsl:function>

  <!-- FORM's xfc:lens attributes outside a bind and outside instance data:
       the empty sequence, or the exception on the first. -->
  <xsl:function name="xfc:lens-placement" as="empty-sequence()">
    <xsl:param name="form" as="node()"/>
    <xsl:for-each select="($form//@xfc:lens[not(parent::xf:bind)][not(../ancestor::xf:instance)])[1]">
      <xsl:sequence select="xfc:lens-exception(.., 'xfc:lens is declared on xf:bind only')"/>
    </xsl:for-each>
  </xsl:function>

</xsl:stylesheet>
