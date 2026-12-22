<?xml version="1.0" encoding="UTF-8"?>
<!-- specs/to-semantic-rfchtml.xsl — an RFC published before RFC XML, as the
     RFC Editor's HTML (its text in pre, each section's heading an anchor
     class="selflink" id="section-2.3.2" or "appendix-A.1", each page break
     a span class="grey"), raised to the same semantic form as
     to-semantic-rfcxml.xsl's, so the tests read both alike.

     THE FORM
       rfc       number, title, provenance (as to-semantic-rfcxml.xsl's)
       section   number ("2.3.2", "a.1"), title, source (an XPointer to its
                 anchor); its text kept whole (text), the page breaks left
                 out; and lifted from it:
         dump       a labelled hex dump ("Plaintext:" then lines
                    "000  4c 61 ...", or "1a:e1:0b:..."): label, hex
         state      sixteen 32-bit words printed four to a line under a
                    heading ("ChaCha state after 20 rounds"): label, words
         statement  "name = value", its value's indented continuation lines
                    rejoined (a bullet "o  " left off): name, value, and hex
                    when the value is 0x... or colon-separated octets,
                    unwrapped
         step       a step of a trace (RFC 8448's "{client}  construct a
                    ClientHello handshake message:"): n (its place in the
                    section), actor, action; and each value printed under
                    it ("public key (32 octets):  99 38 ..."): name, octets
                    (the count the RFC states, when it states one), and hex
                    when the value is octets, its continuation lines
                    rejoined across any page break, else text
     The text is kept whole, so whatever is not lifted is still there. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xf="urn:selvedge-quic:semantic"
    exclude-result-prefixes="#all">

  <xsl:output method="xml" encoding="UTF-8" indent="yes"/>

  <xsl:param name="source" as="xs:string" select="''"/>
  <xsl:param name="source-sha256" as="xs:string" select="''"/>
  <xsl:param name="stylesheet-sha256" as="xs:string" select="''"/>

  <!-- the RFC's number: its HTML (converted from its text) says it only in
       its running headers, which are left out -->
  <xsl:param name="number" as="xs:string" select="''"/>

  <xsl:template match="/">
    <rfc number="{$number}"
         title="{normalize-space((//*:span[@class = 'h1'])[1])}"
         source="{$source}" source-sha256="{$source-sha256}"
         stylesheet="to-semantic-rfchtml.xsl" stylesheet-sha256="{$stylesheet-sha256}">
      <xsl:for-each-group select="//*:pre//(text()[not(ancestor::*:span[@class = 'grey'])] | *:a[@class = 'selflink'])"
                          group-starting-with="*:a[@class = 'selflink']">
        <xsl:variable name="anchor" select="current-group()[1][self::*:a]"/>
        <xsl:if test="$anchor">
          <xsl:variable name="text" select="string-join(current-group()[. instance of text()], '')"/>
          <xsl:call-template name="section">
            <xsl:with-param name="anchor" select="$anchor"/>
            <xsl:with-param name="text" select="$text"/>
          </xsl:call-template>
        </xsl:if>
      </xsl:for-each-group>
    </rfc>
  </xsl:template>

  <xsl:template name="section">
    <xsl:param name="anchor" as="element()"/>
    <xsl:param name="text" as="xs:string"/>
    <xsl:variable name="id" select="string($anchor/@id)"/>
    <xsl:variable name="lines" select="tokenize($text, '\n')"/>
    <xsl:variable name="kinds" select="$lines ! xf:kind(.)"/>
    <section number="{lower-case(if (starts-with($id, 'appendix-')) then substring-after($id, 'appendix-') else substring-after($id, 'section-'))}"
             title="{normalize-space(replace($lines[1], '^\s*(Appendix\s+)?[0-9A-Za-z.]+?\.\s+', ''))}"
             source="xpointer(//*:a[@id='{$id}'])">
      <text><xsl:value-of select="$text"/></text>
      <!-- labelled hex dumps -->
      <xsl:for-each select="index-of($kinds, 'label')">
        <xsl:variable name="i" select="."/>
        <xsl:variable name="end" select="(for $j in ($i + 1) to count($lines) return $j[not($kinds[$j] = ('dump', 'colon', 'blank'))], count($lines) + 1)[1]"/>
        <xsl:variable name="body" select="for $j in ($i + 1) to ($end - 1) return $j[$kinds[$j] = ('dump', 'colon')]"/>
        <xsl:if test="exists($body)">
          <dump label="{normalize-space(replace($lines[$i], ':\s*$', ''))}"
                hex="{string-join(for $j in $body return xf:line-hex($lines[$j], $kinds[$j]), '')}"/>
        </xsl:if>
      </xsl:for-each>
      <!-- printed states: four lines of four words, under the line naming them -->
      <xsl:for-each select="for $j in index-of($kinds, 'words') return $j[$j = 1 or $kinds[$j - 1] != 'words']">
        <xsl:variable name="i" select="."/>
        <xsl:variable name="label" select="(for $j in reverse(1 to ($i - 1)) return $j[$kinds[$j] = ('other', 'label')])[1]"/>
        <state label="{normalize-space(replace($lines[$label], ':\s*$', ''))}"
               words="{normalize-space(string-join($lines[position() ge $i and position() lt $i + 4], ' '))}"/>
      </xsl:for-each>
      <!-- a trace's steps and the values under each -->
      <xsl:variable name="steps" select="index-of($kinds, 'step')"/>
      <xsl:for-each select="$steps">
        <xsl:variable name="i" select="."/>
        <xsl:variable name="next" select="($steps[. gt $i], count($lines) + 1)[1]"/>
        <step n="{position()}" actor="{replace($lines[$i], '^\s*\{([a-z]+)\}.*$', '$1')}"
              action="{normalize-space(replace($lines[$i], '^\s*\{[a-z]+\}\s+(.*?):?\s*$', '$1'))}">
          <xsl:for-each select="for $j in ($i + 1) to ($next - 1) return $j[$kinds[$j] = 'tvalue']">
            <xsl:variable name="j" select="."/>
            <xsl:variable name="end" select="(for $k in ($j + 1) to ($next - 1) return $k[not($kinds[$k] = ('tcont', 'blank'))], $next)[1]"/>
            <xsl:variable name="head" select="replace($lines[$j], '^\s*([^:]*?):\s+(.*)$', '$1')"/>
            <xsl:variable name="first" select="normalize-space(replace($lines[$j], '^\s*[^:]*?:\s+(.*)$', '$1'))"/>
            <xsl:variable name="rest" select="for $k in ($j + 1) to ($end - 1) return $lines[$k][$kinds[$k] = 'tcont']"/>
            <value name="{normalize-space(replace($head, '\s*\(\d+ octets\)$', ''))}">
              <xsl:if test="matches($head, '\(\d+ octets\)$')">
                <xsl:attribute name="octets" select="replace($head, '^.*\((\d+) octets\)$', '$1')"/>
              </xsl:if>
              <xsl:choose>
                <xsl:when test="matches($first, '^([0-9a-f]{2} )*[0-9a-f]{2}$')">
                  <xsl:attribute name="hex" select="replace(string-join(($first, $rest), ''), '\s', '')"/>
                </xsl:when>
                <xsl:otherwise>
                  <xsl:attribute name="text" select="normalize-space(string-join(($first, $rest), ' '))"/>
                </xsl:otherwise>
              </xsl:choose>
            </value>
          </xsl:for-each>
        </step>
      </xsl:for-each>
      <!-- statements, their continuation lines rejoined -->
      <xsl:for-each select="index-of($kinds, 'statement')">
        <xsl:variable name="i" select="."/>
        <xsl:variable name="end" select="(for $j in ($i + 1) to count($lines) return $j[$kinds[$j] != 'hexcont'], count($lines) + 1)[1]"/>
        <xsl:variable name="joined" select="normalize-space(string-join($lines[position() ge $i and position() lt $end], ' '))"/>
        <xsl:variable name="value" select="normalize-space(substring-after($joined, '='))"/>
        <statement name="{normalize-space(replace(substring-before($joined, '='), '^o\s+', ''))}" value="{$value}">
          <xsl:choose>
            <xsl:when test="matches($value, '^\(?0x[0-9a-f]')">
              <xsl:attribute name="hex" select="replace(replace($value, '^\(?0x([0-9a-f ]+).*$', '$1', 's'), ' ', '')"/>
            </xsl:when>
            <xsl:when test="matches($value, '^\(?[0-9a-f]{2}:')">
              <xsl:attribute name="hex" select="replace(replace($value, '^\(?([0-9a-f: ]+).*$', '$1', 's'), '[: ]', '')"/>
            </xsl:when>
          </xsl:choose>
        </statement>
      </xsl:for-each>
      <!-- tables drawn in ASCII art (RFC 7541's Table 1), across page
           breaks: a row for each line between bars, its head the first
           when a rule follows it -->
      <xsl:variable name="drawn" select="$lines ! (if (matches(., '^\s*\|.*\|\s*$')) then 'bar'
                                                   else if (matches(., '^\s*\+[-+]+\+\s*$')) then 'rule'
                                                   else if (normalize-space(.)) then 'x' else 'blank')"/>
      <xsl:for-each select="for $j in index-of($drawn, 'bar')
                            return $j[not((for $k in reverse(1 to ($j - 1)) return $drawn[$k][. = ('bar', 'x')])[1] = 'bar')]">
        <xsl:variable name="i" select="."/>
        <xsl:variable name="end" select="(for $k in ($i + 1) to count($lines) return $k[$drawn[$k] = 'x'], count($lines) + 1)[1]"/>
        <xsl:variable name="rows" select="for $k in $i to ($end - 1) return $k[$drawn[$k] = 'bar']"/>
        <xsl:variable name="headed" select="count($rows) gt 1
                                            and (for $k in ($rows[1] + 1) to ($end - 1) return $drawn[$k][. != 'blank'])[1] = 'rule'"/>
        <table n="{position()}">
          <xsl:for-each select="$rows">
            <xsl:element name="{if ($headed and position() = 1) then 'head' else 'row'}">
              <xsl:for-each select="tokenize(replace($lines[current()], '^\s*\||\|\s*$', ''), '\|')">
                <cell><xsl:value-of select="normalize-space(.)"/></cell>
              </xsl:for-each>
            </xsl:element>
          </xsl:for-each>
        </table>
      </xsl:for-each>
      <!-- a Huffman code's rows (RFC 7541 Appendix B): "'0' ( 48)
           |00000  0  [ 5]", "EOS (256) ..."; its bits joined -->
      <xsl:variable name="huffman" select="'^\s*(''.''\s+|EOS\s+)?\(\s*(\d+)\)\s+((\|[01]+)+)\s+([0-9a-f]+)\s+\[\s*(\d+)\]\s*$'"/>
      <xsl:for-each select="$lines[matches(., $huffman)]">
        <code sym="{replace(., $huffman, '$2')}" bits="{replace(replace(., $huffman, '$3'), '\|', '')}"
              hex="{replace(., $huffman, '$5')}" len="{replace(., $huffman, '$6')}"/>
      </xsl:for-each>
      <!-- an HPACK example (RFC 7541 Appendix C.2-C.6): the header list to
           encode, the encoded octets, the dynamic table after (each entry,
           its size, a wrapped value rejoined; the table's size), and the
           header list decoded -->
      <xsl:variable name="dump-line" select="'^\s*([0-9a-f]{2,4} )*[0-9a-f]{2,4}\s+\|'"/>
      <xsl:variable name="encode" select="index-of($lines ! normalize-space(), 'Header list to encode:')"/>
      <xsl:variable name="hex" select="index-of($lines ! normalize-space(), 'Hex dump of encoded data:')"/>
      <xsl:if test="exists($encode) and exists($hex)">
        <!-- "Dynamic Table (after decoding):" and its entries, or on one line
             "Dynamic table (after decoding): empty." (C.2.2, C.2.3) -->
        <xsl:variable name="after" select="(for $k in 1 to count($lines)
                                            return $k[matches($lines[$k], '^\s*Dynamic [Tt]able \(after decoding\):')])[1]"/>
        <xsl:variable name="decoded" select="index-of($lines ! normalize-space(), 'Decoded header list:')"/>
        <xsl:variable name="dump-end" select="(for $k in ($hex + 1) to count($lines)
                                               return $k[normalize-space($lines[$k]) and not(matches($lines[$k], $dump-line))],
                                               count($lines) + 1)[1]"/>
        <example>
          <encode>
            <xsl:for-each select="$lines[position() gt $encode and position() lt $hex][normalize-space()]">
              <xsl:call-template name="header-field"/>
            </xsl:for-each>
          </encode>
          <octets hex="{string-join(for $k in ($hex + 1) to ($dump-end - 1)
                                     return $lines[$k][matches(., $dump-line)] ! replace(substring-before(., '|'), '\s', ''), '')}"/>
          <xsl:if test="exists($after)">
            <xsl:variable name="table" select="$lines[position() gt $after and position() lt ($decoded, count($lines) + 1)[1]][normalize-space()]"/>
            <dynamic-table size="{($table[matches(., '^\s*Table size:')] ! replace(., '^\s*Table size:\s*(\d+).*$', '$1'), '0')[1]}">
              <xsl:for-each select="index-of($table ! (if (matches(., '^\s*\[\s*\d+\]')) then 'entry' else 'more'), 'entry')">
                <xsl:variable name="e" select="."/>
                <xsl:variable name="joined" select="normalize-space(string-join(($table[$e],
                    for $k in ($e + 1) to count($table) return $table[$k][not(matches(., '^\s*(\[\s*\d+\]|Table size:)'))]
                      [every $m in ($e + 1) to $k satisfies not(matches($table[$m], '^\s*(\[\s*\d+\]|Table size:)'))]), ' '))"/>
                <entry index="{replace($joined, '^\[\s*(\d+)\].*$', '$1')}" size="{replace($joined, '^\[\s*\d+\]\s*\(s =\s*(\d+)\).*$', '$1')}">
                  <xsl:variable name="field" select="replace($joined, '^\[\s*\d+\]\s*\(s =\s*\d+\)\s*', '')"/>
                  <xsl:attribute name="name" select="replace($field, '^(:?[^:]+):.*$', '$1')"/>
                  <xsl:attribute name="value" select="replace($field, '^:?[^:]+:\s?', '')"/>
                </entry>
              </xsl:for-each>
            </dynamic-table>
          </xsl:if>
          <xsl:if test="exists($decoded)">
            <decoded>
              <!-- up to the blank line after it (the last example runs on
                   into the Acknowledgments, which have no number) -->
              <xsl:variable name="first" select="(for $k in ($decoded + 1) to count($lines) return $k[normalize-space($lines[$k])])[1]"/>
              <xsl:variable name="last" select="(for $k in $first to count($lines) return $k[not(normalize-space($lines[$k]))], count($lines) + 1)[1]"/>
              <xsl:for-each select="$lines[position() ge $first and position() lt $last]">
                <xsl:call-template name="header-field"/>
              </xsl:for-each>
            </decoded>
          </xsl:if>
        </example>
      </xsl:if>
    </section>
  </xsl:template>

  <!-- A header field as an HPACK example prints it, "name: value", a
       pseudo-header's name beginning with its colon (":method: GET"). -->
  <xsl:template name="header-field">
    <field name="{replace(normalize-space(.), '^(:?[^:]+):.*$', '$1')}"
           value="{replace(normalize-space(.), '^:?[^:]+:\s?', '')}"/>
  </xsl:template>

  <!-- What a line of an RFC's text is, for lifting. -->
  <xsl:function name="xf:kind" as="xs:string">
    <xsl:param name="line" as="xs:string"/>
    <xsl:sequence select="
      if (not(normalize-space($line))) then 'blank'
      else if (matches($line, '^\s*\{(client|server)\}\s')) then 'step'
      else if (matches($line, '^\s{6}[A-Za-z][A-Za-z0-9 _-]*( \(\d+ octets\))?:\s{2}\S')) then 'tvalue'
      else if (matches($line, '^\s*\d{3}  [0-9a-f]{2}( [0-9a-f]{2})*')) then 'dump'
      else if (matches($line, '^\s*([0-9a-f]{2}:)+[0-9a-f]{2}:?\s*$')) then 'colon'
      else if (matches($line, '^\s+[0-9a-f]{8}\s+[0-9a-f]{8}\s+[0-9a-f]{8}\s+[0-9a-f]{8}\s*$')) then 'words'
      else if (matches($line, '^\s*[A-Za-z0-9][^=]*:\s*$')) then 'label'
      else if (matches($line, '^\s*(o\s+)?[A-Za-z][A-Za-z0-9 _-]*\s=\s')) then 'statement'
      else if (matches($line, '^\s+(0x)?[0-9a-f]{2}[0-9a-f:]')) then 'hexcont'
      else if (matches($line, '^\s{9,}([0-9a-f]{2} )*[0-9a-f]{2}\s*$')) then 'tcont'
      else 'other'"/>
  </xsl:function>

  <!-- The octets a dump's line holds, as hex. -->
  <xsl:function name="xf:line-hex" as="xs:string">
    <xsl:param name="line" as="xs:string"/>
    <xsl:param name="kind" as="xs:string"/>
    <xsl:sequence select="
      if ($kind = 'dump') then replace(replace($line, '^\s*\d{3}  ((?:[0-9a-f]{2} )*[0-9a-f]{2}).*$', '$1'), ' ', '')
      else replace($line, '[:\s]', '')"/>
  </xsl:function>

</xsl:stylesheet>
