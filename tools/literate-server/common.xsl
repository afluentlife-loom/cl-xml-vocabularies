<?xml version="1.0" encoding="UTF-8"?>
<!-- tools/literate-server/common.xsl — what every view of the literate code
     server shares (internal record of 2026-11-30, decision of 2026-11-30): the page frame, prose with its
     links, and the feedback note. Included by file.xsl, form.xsl,
     map-html.xsl, spec.xsl and coverage.xsl.

     PROSE LINKS. A comment's or docstring's text is split by one pattern:
     a .lisp path (the projection's @path-pattern) is linked to its file view
     only when the projection lists it as held by the served tree (ls:path
     @shipped='yes'); a record id is linked only in the local view and only
     when the tree holds the record (ls:record) — the published view links
     none, whatever the tree holds; spec:KEY#ANCHOR is linked to that
     anchor's page. Nothing else in prose becomes a link. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:ls="urn:cl-xml-vocabularies:literate-server"
    xmlns:fb="urn:cl-xml-vocabularies:literate-feedback"
    exclude-result-prefixes="ls fb">

  <xsl:output method="html" html-version="5" encoding="UTF-8" indent="no"/>

  <xsl:param name="published" select="string(/ls:file/@published)"/>
  <xsl:param name="feedback" select="string(/ls:file/@feedback)"/>

  <xsl:variable name="doc" select="/"/>
  <xsl:variable name="notes" select="/ls:file/fb:feedback/fb:note"/>

  <xsl:key name="path" match="ls:path" use="@name"/>
  <xsl:key name="record" match="ls:record" use="@id"/>

  <xsl:template name="page">
    <xsl:param name="title" as="xs:string" xmlns:xs="http://www.w3.org/2001/XMLSchema"/>
    <xsl:param name="address" select="''"/>
    <xsl:param name="body"/>
    <html lang="en">
      <head>
        <meta charset="utf-8"/>
        <meta name="viewport" content="width=device-width, initial-scale=1"/>
        <title><xsl:value-of select="$title"/></title>
        <style>
:root { --bg: #fdfdfb; --fg: #222; --muted: #666; --rule: #ddd; --code: #f4f3ee; --link: #1a5fb4; }
@media (prefers-color-scheme: dark) { :root { --bg: #1b1b1a; --fg: #ddd; --muted: #999; --rule: #333; --code: #262624; --link: #8ab4f8; } }
body { background: var(--bg); color: var(--fg); max-width: 60rem; margin: 1.5rem auto; padding: 0 1rem; font: 16px/1.5 Georgia, serif; }
a { color: var(--link); }
nav.top { font: 13px/1.4 ui-monospace, Menlo, monospace; color: var(--muted); border-bottom: 1px solid var(--rule); padding-bottom: .4rem; }
h1 { font-size: 1.4rem; } h2 { font-size: 1.1rem; margin-top: 1.6rem; }
code, pre, .mono { font: 13px/1.45 ui-monospace, Menlo, monospace; }
pre { background: var(--code); padding: .7rem; overflow-x: auto; }
pre.raw { opacity: .65; }
.prose p, p.doc { white-space: pre-wrap; margin: .5rem 0; }
p.doc { border-left: 3px solid var(--rule); padding-left: .7rem; }
section.form { border-top: 1px solid var(--rule); margin-top: 1.2rem; }
section.form h3 { font: 600 14px/1.3 ui-monospace, Menlo, monospace; margin: .7rem 0 .3rem; }
.line, .muted { color: var(--muted); font-size: 12px; }
table { border-collapse: collapse; font-size: 14px; } td, th { padding: .15rem .6rem; border-bottom: 1px solid var(--rule); text-align: left; vertical-align: top; }
.notes { border-top: 2px solid var(--rule); margin-top: 2rem; }
.note { margin: .4rem 0; } .note .when { color: var(--muted); font-size: 12px; }
textarea { width: 100%; min-height: 4rem; font: inherit; }
details > summary { cursor: pointer; }
        </style>
      </head>
      <body>
        <nav class="top"><a href="/">system map</a> · <a href="/coverage">spec coverage</a> · <a href="/linkbase.xml">linkbase</a></nav>
        <xsl:copy-of select="$body"/>
        <xsl:call-template name="notes">
          <xsl:with-param name="address" select="$address"/>
        </xsl:call-template>
      </body>
    </html>
  </xsl:template>

  <xsl:template name="notes">
    <xsl:param name="address"/>
    <xsl:variable name="mine" select="$notes[@page = $address]"/>
    <xsl:if test="exists($mine) or $feedback = 'yes'">
      <div class="notes">
        <h2>Notes on this page</h2>
        <xsl:for-each select="$mine">
          <div class="note"><span class="when"><xsl:value-of select="@time"/></span><xsl:text> </xsl:text><xsl:value-of select="."/></div>
        </xsl:for-each>
        <xsl:if test="$feedback = 'yes'">
          <form method="post" action="/feedback">
            <input type="hidden" name="page" value="{$address}"/>
            <textarea name="text" placeholder="A note on this page, for the next session"/>
            <button type="submit">Add note</button>
          </form>
        </xsl:if>
      </div>
    </xsl:if>
  </xsl:template>

  <xsl:template name="prose">
    <xsl:param name="text" as="xs:string" xmlns:xs="http://www.w3.org/2001/XMLSchema"/>
    <xsl:variable name="paths" select="string($doc/ls:file/@path-pattern)"/>
    <xsl:variable name="records" select="string($doc/ls:file/@record-pattern)"/>
    <xsl:analyze-string select="$text"
        regex="{if ($paths) then concat('(', $paths, ')|(', $records, ')|') else ''}spec:([a-z0-9-]+)#([A-Za-z0-9._:-]*[A-Za-z0-9_])">
      <xsl:matching-substring>
        <xsl:choose>
          <xsl:when test="$paths and regex-group(1)">
            <xsl:choose>
              <xsl:when test="key('path', regex-group(1), $doc)/@shipped = 'yes'">
                <a href="/file?path={encode-for-uri(regex-group(1))}"><xsl:value-of select="."/></a>
              </xsl:when>
              <xsl:otherwise><xsl:value-of select="."/></xsl:otherwise>
            </xsl:choose>
          </xsl:when>
          <xsl:when test="$paths and regex-group(2)">
            <xsl:choose>
              <xsl:when test="$published != 'yes' and key('record', regex-group(2), $doc)">
                <a href="/record?id={regex-group(2)}"><xsl:value-of select="."/></a>
              </xsl:when>
              <xsl:otherwise><xsl:value-of select="."/></xsl:otherwise>
            </xsl:choose>
          </xsl:when>
          <xsl:otherwise>
            <xsl:variable name="k" select="if ($paths) then 3 else 1"/>
            <a href="/spec?key={encode-for-uri(regex-group($k))}&amp;anchor={encode-for-uri(regex-group($k + 1))}"><xsl:value-of select="."/></a>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:matching-substring>
      <xsl:non-matching-substring><xsl:value-of select="."/></xsl:non-matching-substring>
    </xsl:analyze-string>
  </xsl:template>

  <xsl:template name="cites">
    <xsl:param name="cites"/>
    <xsl:if test="exists($cites)">
      <table>
        <tr><th>citation</th><th>spec</th><th>role</th><th>anchor</th></tr>
        <xsl:for-each select="$cites">
          <tr>
            <td class="mono"><xsl:value-of select="@ref"/></td>
            <td><xsl:value-of select="(@spec-title, @key)[. != ''][1]"/></td>
            <td><xsl:value-of select="@role"/></td>
            <td>
              <xsl:choose>
                <xsl:when test="@status = 'resolved'">
                  <a href="{@url}"><xsl:value-of select="(@title, @anchor)[. != ''][1]"/></a>
                  <xsl:text> · </xsl:text>
                  <a href="/spec?key={encode-for-uri(@key)}&amp;anchor={encode-for-uri(@anchor)}">implemented by</a>
                </xsl:when>
                <xsl:otherwise>
                  <span class="muted"><xsl:value-of select="@status"/></span>
                  <xsl:if test="@url"><xsl:text> · </xsl:text><a href="{@url}">the specification</a></xsl:if>
                </xsl:otherwise>
              </xsl:choose>
            </td>
          </tr>
        </xsl:for-each>
      </table>
    </xsl:if>
  </xsl:template>

  <xsl:function name="ls:form-url" as="xs:string" xmlns:xs="http://www.w3.org/2001/XMLSchema">
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="pointer" as="xs:string"/>
    <xsl:sequence select="concat('/form?path=', encode-for-uri($path), '&amp;pointer=', encode-for-uri($pointer))"/>
  </xsl:function>

</xsl:stylesheet>
