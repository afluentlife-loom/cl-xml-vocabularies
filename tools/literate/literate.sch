<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/literate/literate.sch — the RULES of a literate XHTML source that its
  grammar (literate.rnc beside this file) cannot state. Each assertion has
  an id; the gate suite literate-schema checks every managed file against
  both schemas, and an invalid fixture per assertion
  (test/literate/invalid/) shows each one can fail.

  The rules are tools/literate.lisp's own invariants, as WEAVE produces them
  and TANGLE / ABSORB rely on them. A test whose second half would raise an
  error when the first does not apply is written if-then-else, never
  "not(A) or B": XPath does not promise to evaluate an "or" left first.
-->
<sch:schema xmlns:sch="http://purl.oclc.org/dsdl/schematron" queryBinding="xslt3"
            schematronEdition="2025">
  <sch:title>Literate XHTML source</sch:title>
  <sch:ns prefix="h" uri="http://www.w3.org/1999/xhtml"/>
  <sch:ns prefix="xs" uri="http://www.w3.org/2001/XMLSchema"/>
  <sch:ns prefix="xi" uri="http://www.w3.org/2001/XInclude"/>

  <sch:pattern id="file">
    <sch:title>One file</sch:title>
    <sch:rule context="/h:html">
      <sch:assert id="one-file" test="count(distinct-values(//@data-tangle)) le 1">
        Every tangled element projects to the same .lisp; found
        <sch:value-of select="string-join(distinct-values(//@data-tangle), ', ')"/>.
      </sch:assert>
      <sch:assert id="title-names-file" test="empty(//@data-tangle) or h:head/h:title = (//@data-tangle)[1]">
        The title names the file the document tangles to.
      </sch:assert>
    </sch:rule>
  </sch:pattern>

  <sch:pattern id="forms">
    <sch:title>Forms and their identities</sch:title>
    <sch:rule context="h:section">
      <sch:let name="code" value="h:pre/h:code"/>
      <sch:let name="identity" value="substring-after($code/@data-for, '#')"/>
      <!-- the block's TEXT: inline, or — a pinned block (repin.xsl) — the
           definition at its pinned commit -->
      <sch:let name="text"
          value="if ($code/xi:include)
                 then (if (unparsed-text-available(concat($code/xi:include/@href, '#', $code/xi:include/@fragid)))
                       then unparsed-text(concat($code/xi:include/@href, '#', $code/xi:include/@fragid))
                       else '')
                 else string($code)"/>
      <sch:assert id="data-for-file" test="substring-before($code/@data-for, '#') = $code/@data-tangle">
        data-for is the tangled file, "#", and the identity.
      </sch:assert>
      <!-- The section id — the identity with each character outside
           [letters digits _ . -] made "." — and its uniqueness rule were
           retired 2026-10-03: the block's address is now its TYPED id, the
           code's xml:id (typed-id.sch ties it to data-for and keeps it
           unique; literate.rnc requires it on every definition). The old id
           was lossy and collided for distinct definitions. -->
      <sch:assert id="unique-identity" test="count(//h:code[substring-after(@data-for, '#') = $identity]) = 1">
        The identity <sch:value-of select="$identity"/> addresses one form only.
      </sch:assert>
      <!-- identities are revision-URI pointers: function(p::f), variable(…),
           type(…), method(…), package(p), form(in-package p), form(n) -->
      <sch:let name="symbol-package"
          value="if (matches($identity, '^(function|variable|type|method)\('))
                 then replace($identity, '^[a-z]+\((\(setf )?([^\s()]+?)::.*$', '$2', 's') else ''"/>
      <!-- the name as WRITTEN in the code: a qualified one (fn:handle-doc) is
           that package's symbol, whatever the file's in-package says -->
      <sch:let name="written-name" value="tokenize(normalize-space(substring($text, 2)), '\s+')[2]"/>
      <sch:assert id="package"
          test="$symbol-package = ''
                or (contains($written-name, ':') and not(starts-with($written-name, ':')) and not(starts-with($written-name, '#:')))
                or $symbol-package
                   = (for $in in (preceding::h:code[starts-with(substring-after(@data-for, '#'), 'form(in-package ')])[last()]
                      return substring-before(substring-after($in/@data-for, '#form(in-package '), ')'),
                      'common-lisp-user')[1]">
        A definition's identity names the package the file is in at that point
        (<sch:value-of select="$symbol-package"/>), unless the code names it qualified.
      </sch:assert>
      <sch:assert id="anonymous-order"
          test="if (matches($identity, '^form\(\d+\)$'))
                then xs:integer(replace($identity, '^form\((\d+)\)$', '$1'))
                     = count(preceding::h:code[matches(substring-after(@data-for, '#'), '^form\(\d+\)$')])
                else true()">
        Anonymous forms are numbered form(0), form(1), … in document order.
      </sch:assert>
      <sch:assert id="form-start" test="matches($text, '^[^;\s]')">
        A code block begins with its form — not with a comment or blank space,
        which belong to the prose and raw blocks around it.
      </sch:assert>
      <sch:assert id="heading" test="normalize-space(h:h3) != ''">
        The heading names the definer and the name.
      </sch:assert>
    </sch:rule>
  </sch:pattern>

  <sch:pattern id="pins">
    <sch:title>Pinned blocks (repin.xsl)</sch:title>
    <sch:rule context="h:code[xi:include]">
      <sch:let name="inc" value="xi:include"/>
      <sch:assert id="pin-whole" test="count(node()) = 1">
        A pinned block holds its xi:include and nothing else — text beside a
        pin is an edit the pin would hide.
      </sch:assert>
      <sch:assert id="pin-address"
          test="matches($inc/@href, '^rev:[^@/]+@[0-9a-f]{40}/')
                and substring-after($inc/@href, '/') = @data-tangle
                and $inc/@parse = 'text/x-lisp'
                and $inc/@fragid = substring-after(@data-for, '#')">
        A pin is rev:REPO@FULL-SHA/ the tangled file, parse="text/x-lisp", and the
        block's identity as fragid (<sch:value-of select="$inc/@href"/>
        #<sch:value-of select="$inc/@fragid"/>).
      </sch:assert>
      <sch:assert id="pin-resolves"
          test="unparsed-text-available(concat($inc/@href, '#', $inc/@fragid))">
        The pin identifies a definition at its commit
        (<sch:value-of select="$inc/@href"/>#<sch:value-of select="$inc/@fragid"/>).
      </sch:assert>
    </sch:rule>
  </sch:pattern>

  <sch:pattern id="prose">
    <sch:title>Prose</sch:title>
    <sch:rule context="h:div[@class = 'prose']/h:p">
      <sch:assert id="no-trailing-space" test="not(matches(., '[ \t](&#10;|$)'))">
        A prose line ends without a space or tab: weaving keeps such a comment
        raw, because the prefix cannot restore it.
      </sch:assert>
      <sch:assert id="no-edge-newline" test="not(matches(., '^&#10;|&#10;$'))">
        A paragraph neither begins nor ends with a newline: a blank line
        separates paragraphs, and is written as the paragraph boundary.
      </sch:assert>
    </sch:rule>
  </sch:pattern>

  <sch:pattern id="layout">
    <sch:title>Layout</sch:title>
    <sch:rule context="*[@data-tangle][following::*[@data-tangle]]">
      <sch:assert id="separated" test="xs:integer(@data-nl) ge 1">
        Every tangled element but the last is followed by a newline; with
        none, two blocks would run together on one line of the .lisp.
      </sch:assert>
    </sch:rule>
  </sch:pattern>
</sch:schema>
