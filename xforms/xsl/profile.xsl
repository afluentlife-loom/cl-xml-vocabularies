<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/xsl/profile.xsl — THE VERSION DOOR of the XForms compiler (Q4,
     docs/backlog/xforms-compiler.xhtml §1.4; XL4, 2026-10-16).

     XForms 1.1 §3.3.1: model/@version is a versionList; "If one or more
     versions are indicated by this attribute on the default model, then an
     XForms Processor must support at least one of the listed language
     versions of XForms. Otherwise, the XForms Processor must terminate
     processing after dispatching the event xforms-version-exception".

     xfc:profile is the ONE reader of @version in the compiler, as
     xslt-40-compile-p is the XSLT side's one reader of a stylesheet's version;
     every version-dependent behaviour asks xfc:xforms-20-p. The guard that
     nothing else reads @version is xforms/test/xl4-compiler.lisp's. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <!-- The profile the default model's version list selects: "1.1" when the
       list is empty or names 1.0 or 1.1 (an XForms 1.1 processor processes
       both); otherwise the xforms-version-exception (XForms 1.1 §4.5.3),
       until a 2.0 profile exists. -->
  <xsl:function name="xfc:profile" as="xs:string">
    <xsl:param name="model" as="element(xf:model)?"/>
    <xsl:variable name="versions" as="xs:string*"
                  select="tokenize(normalize-space(string($model/@version)), ' ')"/>
    <xsl:sequence select="if (empty($versions) or $versions = ('1.0', '1.1')) then '1.1'
                          else error(QName('http://www.w3.org/2002/xforms', 'xforms-version-exception'),
                                     concat('no supported XForms version in the default model''s version list &quot;',
                                            string($model/@version), '&quot; (XForms 1.1 §3.3.1)'))"/>
  </xsl:function>

  <!-- Every version-dependent behaviour asks here, never @version. -->
  <xsl:function name="xfc:xforms-20-p" as="xs:boolean">
    <xsl:param name="form" as="node()"/>
    <xsl:sequence select="xfc:profile(($form//xf:model)[1]) eq '2.0'"/>
  </xsl:function>

</xsl:stylesheet>
