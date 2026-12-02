<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/data/emitter-validity-rules.sch — the emitters' rules for pending
     as distinct from invalid (form partial validation, intel-fe E1,
     2026-10-22; docs/backlog/form-partial-validation.xhtml, "What the
     emitters would need": "emitter-rules.sch would need a rule that a
     pending style is declared wherever an invalid one is").

     OURS, beside emitter-rules.sch rather than in it: that file is a
     verbatim copy of the IB oracle catalogue's, whose header says "Re-copy
     it, never edit it here: the catalogue is its owner". These rules are
     the XForms compiler's own, not Interface Builder's, so they live here
     and the emitters' pins run both.

     One schema over every artefact an emitter writes: the .xib and its
     class manifest (xforms/emit/appkit.xsl), an HTML page
     (xforms/emit/html.xsl), and a substrate document
     (xforms/xsl/substrate.rnc). Each pattern's context names one of them,
     so the others pass it untouched. -->
<sch:schema xmlns:sch="http://purl.oclc.org/dsdl/schematron"
            xmlns:h="http://www.w3.org/1999/xhtml"
            queryBinding="xslt3">
  <sch:title>Pending is never shown as invalid</sch:title>
  <sch:ns prefix="h" uri="http://www.w3.org/1999/xhtml"/>

  <sch:pattern id="V1">
    <sch:title>A .xib binds validity through the validity transformer</sch:title>
    <sch:rule context="binding[ends-with(@keyPath, 'Validity')]">
      <sch:assert id="V1-validity-transformer" role="error"
                  test="dictionary[@key = 'options']/string[@key = 'NSValueTransformerName'] = 'XFormsValidityColor'">
        binding <sch:value-of select="@id"/> reads <sch:value-of select="@keyPath"/> without the
        XFormsValidityColor transformer: the view cannot tell pending from invalid.
      </sch:assert>
    </sch:rule>
  </sch:pattern>

  <sch:pattern id="V2">
    <sch:title>The manifest's validity transformer gives pending its own colour</sch:title>
    <sch:rule context="transformer[@serves = 'validity']">
      <sch:assert id="V2-pending-colour" role="error"
                  test="count(map) = 3 and count(distinct-values(map/@validity)) = 3
                        and map[@validity = 'pending']/@colour ne map[@validity = 'invalid']/@colour">
        transformer <sch:value-of select="@name"/> does not map valid, pending and invalid to three
        colours, pending's not invalid's: a field still to fill would show as an error.
      </sch:assert>
    </sch:rule>
  </sch:pattern>

  <sch:pattern id="V3">
    <sch:title>An HTML page: pending is aria-required, never aria-invalid</sch:title>
    <sch:rule context="h:div[tokenize(@class, '\s+') = 'xforms-pending']">
      <sch:assert id="V3-pending-not-invalid" role="error"
                  test="not(.//@aria-invalid = 'true') and .//@aria-required = 'true'">
        control <sch:value-of select="@data-xf-key"/> is pending but its field is not aria-required, or is
        aria-invalid: an assistive technology would announce an error for a field still to fill.
      </sch:assert>
    </sch:rule>
    <sch:rule context="h:div[tokenize(@class, '\s+') = 'xforms-invalid']">
      <sch:assert id="V3-invalid-announced" role="error" test=".//@aria-invalid = 'true'">
        control <sch:value-of select="@data-xf-key"/> is invalid but its field is not aria-invalid.
      </sch:assert>
    </sch:rule>
  </sch:pattern>

  <sch:pattern id="V4">
    <sch:title>A substrate declares a pending style wherever it declares an invalid one</sch:title>
    <sch:rule context="substrate/rule[@state = 'invalid']">
      <sch:let name="r" value="."/>
      <sch:assert id="V4-pending-style" role="error"
                  test="../rule[@state = 'pending'][string(@key) = string($r/@key)][string(@kind) = string($r/@kind)]
                                                   [string(@property) = string($r/@property)][string(@value) = string($r/@value)]">
        the substrate styles invalid<sch:value-of select="string-join(($r/@key, $r/@kind, $r/@property) ! concat(' ', name(), '=', .), '')"/>
        and declares no pending style for the same selector: a field still to fill would take the default look
        or, in an override, the base's.
      </sch:assert>
    </sch:rule>
  </sch:pattern>
</sch:schema>
