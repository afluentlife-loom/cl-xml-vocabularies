<?xml version="1.0" encoding="utf-8"?>
<!-- tools/typed-id/typed-id.sch — the rules a grammar cannot state about
     typed ids (tools/typed-id/typed-id.rnc states their shape):

       an element's xml:id IS its typed identity: the encoding of the
       pointer its data-for names (with @data-digest, of pointer@digest —
       one version of the definition);
       an `id' beside it, for browser navigation, mirrors it;
       an xml:id is unique in its document.

     The encoding is computed in XPath, from the same rule
     rev-uri:encode-pointer implements in Lisp — two implementations of one
     rule, checked against each other over every pointer in the tree by
     the typed-id gate suite. -->
<schema xmlns="http://purl.oclc.org/dsdl/schematron" queryBinding="xslt3">
  <title>Typed ids: an element's xml:id is its typed identity</title>

  <pattern id="typed-identity">
    <rule context="*[@data-for and @xml:id]">
      <let name="pointer" value="substring-after(@data-for, '#')"/>
      <let name="subject" value="if (@data-digest) then concat($pointer, '@', @data-digest) else $pointer"/>
      <let name="encoded" value="string-join(for $c in string-to-codepoints($subject) return if (matches(codepoints-to-string($c), '^[A-Za-z0-9.\-]$')) then codepoints-to-string($c) else concat('_', $c, '_'), '')"/>
      <assert id="xml-id-is-typed-identity" test="string(@xml:id) = $encoded">xml:id <value-of select="@xml:id"/> is not the typed identity of <value-of select="@data-for"/><value-of select="if (@data-digest) then concat(' at ', @data-digest) else ''"/>, which is <value-of select="$encoded"/>.</assert>
    </rule>
  </pattern>

  <pattern id="id-mirrors-xml-id">
    <rule context="*[@xml:id and @id]">
      <assert id="id-is-xml-id" test="string(@id) = string(@xml:id)">id <value-of select="@id"/> differs from xml:id <value-of select="@xml:id"/>: the navigation id must mirror the typed one.</assert>
    </rule>
  </pattern>

  <pattern id="xml-id-unique">
    <rule context="*[@xml:id]">
      <assert id="xml-id-unique" test="count(//*[@xml:id = current()/@xml:id]) = 1">xml:id <value-of select="@xml:id"/> occurs <value-of select="count(//*[@xml:id = current()/@xml:id])"/> times: one definition, one id (a version adds @digest).</assert>
    </rule>
  </pattern>
</schema>
