<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/xquery-annotated.xsl — render the annotated specification.

  Run through bin/cl-xslt, so the engine renders the document that
  records what building the engine established about the specification
  the engine was generated from. That is not a flourish: it is the same
  loop the document is about, and if the transform language could not
  do this the claim would be weaker.

  The layout is the argument. For each of the REC's own anchors, in the
  REC's order:

    what the SPECIFICATION says     verbatim, copied by the sibling
                                    stylesheet out of the markup
    what this build DECIDED         with the sentence it rests on
    what building it ESTABLISHED    findings, each with the sentence it
                                    answers, its evidence, and what
                                    changed as a result

  Three columns of one argument, not three documents.
-->
<xsl:stylesheet version="3.0"
                xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns="http://www.w3.org/1999/xhtml">

  <xsl:output method="xhtml" indent="yes" encoding="UTF-8"
              doctype-system="about:legacy-compat"/>

  <xsl:template match="/annotated-spec">
    <html lang="en">
      <head>
        <title>XQuery 3.1, annotated by an implementation generated from it</title>
        <style>
          :root { --ink:#1a1a1a; --dim:#666; --rule:#ddd; --spec:#f6f6f4;
                  --confirms:#2d6a4f; --sharpens:#1d4e89; --gap:#9a3412;
                  --artefact:#6b21a8; }
          body { font:16px/1.55 Georgia,'Iowan Old Style',serif; color:var(--ink);
                 max-width:52rem; margin:0 auto; padding:2rem 1.25rem 6rem; }
          h1 { font-size:1.55rem; line-height:1.25; margin:0 0 .3rem; }
          .sub { color:var(--dim); font-size:.95rem; margin:0 0 2rem; }
          .counts { font:13px/1.5 ui-monospace,SFMono-Regular,Menlo,monospace;
                    color:var(--dim); border-top:1px solid var(--rule);
                    border-bottom:1px solid var(--rule); padding:.6rem 0;
                    margin:0 0 2.5rem; }
          section.anchor { margin:0 0 3rem; }
          h2 { font-size:1.12rem; margin:0 0 .1rem; }
          .id { font:12px ui-monospace,SFMono-Regular,Menlo,monospace;
                color:var(--dim); margin:0 0 .9rem; }
          .spec { background:var(--spec); border-left:3px solid #c8c8c2;
                  padding:.75rem .9rem; font-size:.93rem; margin:0 0 1.1rem; }
          .spec b { font-weight:normal; color:var(--dim); font-size:.8rem;
                    letter-spacing:.06em; text-transform:uppercase;
                    display:block; margin-bottom:.35rem; }
          .decision { border-left:3px solid #b8b8b0; padding:0 0 0 .9rem;
                      margin:0 0 1.2rem; }
          .label { font-size:.8rem; letter-spacing:.06em; text-transform:uppercase;
                   color:var(--dim); margin:0 0 .3rem; }
          .quote { font-style:italic; color:#333; margin:0 0 .5rem; }
          .body { white-space:pre-wrap; font-size:.94rem; }
          .finding { border:1px solid var(--rule); border-radius:4px;
                     padding:.85rem 1rem; margin:0 0 .9rem; }
          .kind { font:11px ui-monospace,SFMono-Regular,Menlo,monospace;
                  letter-spacing:.08em; text-transform:uppercase; }
          .kind.confirms { color:var(--confirms); }
          .kind.sharpens { color:var(--sharpens); }
          .kind.gap      { color:var(--gap); }
          .kind.artefact { color:var(--artefact); }
          .fname { font:12px ui-monospace,SFMono-Regular,Menlo,monospace;
                   color:var(--dim); }
          .row { margin:.6rem 0 0; }
          .row .label { display:inline; margin-right:.5rem; }
          .governs { font:12px ui-monospace,SFMono-Regular,Menlo,monospace;
                     color:var(--dim); margin:0 0 1.2rem; }
          .refs { font:12px ui-monospace,SFMono-Regular,Menlo,monospace;
                  color:var(--dim); margin:0 0 1.2rem; line-height:1.7; }
          .refs a { color:inherit; }
          .refs .label { display:inline; margin-right:.5rem; }
          table.rel { border-collapse:collapse; font:12px ui-monospace,SFMono-Regular,Menlo,monospace;
                      width:100%; }
          table.rel th { text-align:left; font-weight:normal; color:var(--dim);
                         border-bottom:1px solid var(--rule); padding:.35rem .5rem; }
          table.rel td { padding:.3rem .5rem; border-bottom:1px solid #f0f0ee; }
          table.rel td.n { text-align:right; color:var(--dim); }
          table.rel a { color:inherit; }
        </style>
      </head>
      <body>
        <h1>XQuery 3.1, annotated by an implementation generated from it</h1>
        <p class="sub">The reader in <code>src/xquery/</code> is generated from this
          specification's own grammar. Building it established things about the
          specification; they are recorded here, against the anchors they answer to.
          <em>Referenced from</em> is the REC's own cross-reference graph, read
          backwards: for a grammar note, it is the list of sections to read before
          writing code against it.</p>
        <p class="counts">
          <xsl:value-of select="@anchors"/> anchors ·
          <xsl:value-of select="@decisions"/> decisions ·
          <xsl:value-of select="@findings"/> findings ·
          <xsl:value-of select="count(//finding[@kind='confirms'])"/> confirms,
          <xsl:value-of select="count(//finding[@kind='sharpens'])"/> sharpens,
          <xsl:value-of select="count(//finding[@kind='gap'])"/> gap,
          <xsl:value-of select="count(//finding[@kind='artefact'])"/> artefact ·
          <xsl:value-of select="@cross-references"/> cross-references, from the REC's own markup
        </p>
        <xsl:apply-templates select="anchor"/>
        <xsl:apply-templates select="reltable"/>
      </body>
    </html>
  </xsl:template>

  <xsl:template match="anchor">
    <section class="anchor" id="{@id}">
      <h2><xsl:value-of select="@label"/></h2>
      <p class="id">#<xsl:value-of select="@id"/>
        <xsl:if test="@governs"> · governs <xsl:value-of select="@governs"/>
          production<xsl:if test="@governs != '1'">s</xsl:if></xsl:if>
      </p>
      <div class="spec"><b>The specification says</b>
        <xsl:value-of select="spec"/>
      </div>
      <xsl:if test="references/to[@annotated='yes']">
        <p class="refs"><span class="label">references</span>
          <xsl:for-each select="references/to[@annotated='yes']">
            <xsl:if test="position() != 1"> · </xsl:if>
            <a href="#{@target}"><xsl:value-of select="@target"/></a>
            <xsl:text> </xsl:text><xsl:value-of select="@count"/>
          </xsl:for-each>
        </p>
      </xsl:if>
      <xsl:if test="referenced-by">
        <p class="refs"><span class="label">referenced from</span>
          <xsl:for-each select="referenced-by/from">
            <xsl:if test="position() != 1"> · </xsl:if>
            <a href="#{@section}"><xsl:value-of select="@section"/></a>
            <xsl:text> </xsl:text><xsl:value-of select="@count"/>
          </xsl:for-each>
        </p>
      </xsl:if>
      <xsl:apply-templates select="decision"/>
      <xsl:if test="governs/production">
        <p class="governs">attached to:
          <xsl:for-each select="governs/production">
            <xsl:if test="position() != 1">, </xsl:if>
            <xsl:value-of select="."/>
          </xsl:for-each>
        </p>
      </xsl:if>
      <xsl:apply-templates select="finding"/>
    </section>
  </xsl:template>

  <!-- The reltable. The REC publishes none; this is derived from the
       links it does publish, so that every edge can be walked from
       either end — the DITA reltable feature, simulated. -->
  <xsl:template match="reltable">
    <section class="anchor" id="reltable">
      <h2>Relationship table</h2>
      <p class="id"><xsl:value-of select="@edges"/> edges between annotated anchors ·
        closure <xsl:value-of select="@closed"/></p>
      <p class="sub">Derived, not published: the REC's prose links are one-way, and this
        table is what makes them walkable from either end. Every edge below also appears
        in its target's <em>referenced from</em> line — that is what closure asserts.</p>
      <table class="rel">
        <thead><tr><th>from</th><th>to</th><th>n</th></tr></thead>
        <tbody>
          <xsl:for-each select="rel">
            <tr>
              <td><a href="#{@from}"><xsl:value-of select="@from"/></a></td>
              <td><a href="#{@to}"><xsl:value-of select="@to"/></a></td>
              <td class="n"><xsl:value-of select="@count"/></td>
            </tr>
          </xsl:for-each>
        </tbody>
      </table>
    </section>
  </xsl:template>

  <xsl:template match="decision">
    <div class="decision">
      <p class="label">The decision taken</p>
      <p class="quote">“<xsl:value-of select="@quote"/>”</p>
      <div class="body"><xsl:value-of select="."/></div>
    </div>
  </xsl:template>

  <xsl:template match="finding">
    <div class="finding">
      <p><span class="kind {@kind}"><xsl:value-of select="@kind"/></span>
        <xsl:text> </xsl:text>
        <span class="fname"><xsl:value-of select="@name"/> · <xsl:value-of select="@status"/></span>
      </p>
      <xsl:if test="says">
        <p class="quote">“<xsl:value-of select="says"/>”</p>
      </xsl:if>
      <div class="body"><xsl:value-of select="statement"/></div>
      <xsl:if test="evidence">
        <div class="row"><span class="label">evidence</span>
          <span class="body"><xsl:value-of select="evidence"/></span></div>
      </xsl:if>
      <xsl:if test="consequence">
        <div class="row"><span class="label">consequence</span>
          <span class="body"><xsl:value-of select="consequence"/></span></div>
      </xsl:if>
    </div>
  </xsl:template>

</xsl:stylesheet>
