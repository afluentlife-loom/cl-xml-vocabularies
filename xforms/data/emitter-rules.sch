<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/data/emitter-rules.sch — COPIED VERBATIM (below this comment) on
     2026-10-19 from the IB oracle catalogue in the Selvedge checkout on the
     M5 (selvedge-studio/xcode-storyboard/ib-oracle/emitter-rules.sch), the
     copy the design note's §3.6 was written from. Its README (the rules'
     evidence) stays there. The AppKit emitter's pins run it, with the
     engine's Schematron, over every .xib the emitter writes
     (xforms/test/xi2-appkit-emitter.lisp, XI2, issue #17). Re-copy it, never
     edit it here: the catalogue is its owner. -->
<!--
  emitter-rules.sch — rules Interface Builder enforces only by failing
  later: at re-save, at load, or at run time. Each was found by experiment;
  its evidence is in README.md under the same R number. For a generator of
  .xib and .storyboard files to run over its output, beside
  ../schema/storyboard.sch (ids and references).

  Parameter: tools-version, the toolsVersion of the Xcode targeted
  (25098 is Xcode 27.1).
-->
<sch:schema xmlns:sch="http://purl.oclc.org/dsdl/schematron"
            queryBinding="xslt3" schemaVersion="ISO19757-3:2025">
  <sch:title>Constraints Interface Builder does not report</sch:title>

  <sch:param name="tools-version" value="'25098'"/>

  <sch:pattern id="R1">
    <sch:title>A tree controller names its children</sch:title>
    <sch:rule context="treeController">
      <sch:assert id="R1-children-key-path" role="error"
                  test="normalize-space(@childrenKeyPath)">
        treeController <sch:value-of select="@id"/> has no childrenKeyPath: it compiles and
        re-saves, and raises NSInternalInconsistencyException when its arrangedObjects are read.
      </sch:assert>
    </sch:rule>
  </sch:pattern>

  <sch:pattern id="R2">
    <sch:title>Nothing in another namespace</sch:title>
    <sch:rule context="*[@*[namespace-uri()]]">
      <sch:report id="R2-foreign-attribute" role="warning" test="true()">
        <sch:value-of select="name()"/> <sch:value-of select="@id"/> carries
        <sch:value-of select="string-join(@*[namespace-uri()] ! name(), ', ')"/>: a re-save drops it,
        and its namespace declaration with it.
      </sch:report>
    </sch:rule>
  </sch:pattern>

  <sch:pattern id="R3">
    <sch:title>The document is from the Xcode targeted</sch:title>
    <sch:rule context="/document">
      <sch:assert id="R3-tools-version" role="warning" test="@toolsVersion = $tools-version">
        toolsVersion is <sch:value-of select="@toolsVersion"/>, not <sch:value-of select="$tools-version"/>:
        the first re-save rewrites the header (R10). An implausible version such as 1 also gives
        clip views new ids on every re-save.
      </sch:assert>
    </sch:rule>
  </sch:pattern>

  <sch:pattern id="R4-R5">
    <sch:title>Table columns as Interface Builder can open them</sch:title>
    <sch:rule context="tableHeaderCell">
      <sch:assert id="R4-header-cell-id" role="error" test="not(@id)">
        tableHeaderCell <sch:value-of select="@id"/> has an id: the file compiles, and a re-save
        fails with status 255 and no message.
      </sch:assert>
    </sch:rule>
    <sch:rule context="tableColumn">
      <sch:assert id="R5-data-cell" role="error" test="*[@key = 'dataCell']">
        tableColumn <sch:value-of select="@id"/> has no dataCell: Interface Builder cannot open
        the document ("cell != nil").
      </sch:assert>
    </sch:rule>
  </sch:pattern>
</sch:schema>
