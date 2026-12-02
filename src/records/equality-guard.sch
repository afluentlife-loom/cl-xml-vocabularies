<?xml version="1.0" encoding="utf-8"?>
<!-- src/records/equality-guard.sch — the boundary's own guard
     (docs/backlog/development-records.xhtml, "Own the equality").

     Runs over the CL CODE DOM of a source file (src/code-dom), not over
     XML: code-dom nodes implement the nav: protocol, so Schematron (and
     RELAX NG, and XSD) validate them as they would any document.

     SCOPE. A file OPTS IN by defining a record (a DEFINE-RECORD form).
     In such a file equality is owned: identity is EQ, record value is
     RECORD=, record-keyed tables come from MAKE-RECORD-TABLE. CL:EQUALP
     means slotwise for a release struct and content-of-table for a dev
     record, so any use of it there lets the representation leak into
     the answer.

     WHAT CODE-DOM SHOWS. Each spelling has its own shape (measured
     2026-10-05), and a rule over one shape silently under-counts:
       (equalp a b), (cl:equalp a b)   call[@name='EQUALP']
       #'equalp                        function-ref/symbol[@name='EQUALP']
       'equalp                         quote/symbol[@name='EQUALP']
     A call head carries its package only AS WRITTEN (@package on
     (pkg:equalp ..), since 2026-10-05; the code DOM reads lexically and
     never resolves a name), so an unqualified EQUALP that shadows CL's is
     indistinguishable from it — reported too, which is the safe side.
     Docstrings and comments are not symbols and never match.

     NOT CHECKED: CL:EQUAL on records (it is EQ on structs in both modes,
     so it cannot diverge between them), and files that compare records
     without defining one (the opt-in is per file). -->
<schema xmlns="http://purl.oclc.org/dsdl/schematron" queryBinding="xslt3">
  <title>Owned equality and copy: no CL:EQUALP or COPY-STRUCTURE in a file that defines records</title>

  <!-- a record is a DEFINE-RECORD definer element since 2026-10-06 (the
       code DOM builds it like defstruct); it was a `call' before, and the
       opt-in read only that shape — so no file opted in and the guard
       reported nothing (the records-guard gate cells caught it) -->
  <let name="opted-in" value="exists(/file//(define-record | call[@name = 'DEFINE-RECORD']))"/>

  <pattern id="equalp-call">
    <rule context="call[@name = 'EQUALP'][$opted-in]">
      <report id="equalp-call" test="true()">EQUALP called in <value-of
        select="(ancestor::*[@name][starts-with(local-name(), 'def')])[last()]/@name"/>:
        say which equality you mean — EQ (identity) or RECORD= (record value).</report>
    </rule>
  </pattern>

  <pattern id="equalp-table">
    <rule context="call[@name = 'MAKE-HASH-TABLE'][$opted-in]">
      <report id="equalp-table"
              test="keyword[@name = 'TEST']/following-sibling::*[1][self::quote or self::function-ref]/symbol[@name = 'EQUALP']">
        MAKE-HASH-TABLE :TEST EQUALP in <value-of
        select="(ancestor::*[@name][starts-with(local-name(), 'def')])[last()]/@name"/>:
        use MAKE-RECORD-TABLE.</report>
    </rule>
  </pattern>

  <pattern id="equalp-designator">
    <rule context="symbol[@name = 'EQUALP'][parent::quote or parent::function-ref][$opted-in]">
      <report id="equalp-designator" test="true()">EQUALP passed as a function designator in <value-of
        select="(ancestor::*[@name][starts-with(local-name(), 'def')])[last()]/@name"/>
        (<value-of select="local-name(..)"/>): pass #'RECORD= or name the equality.</report>
    </rule>
  </pattern>
  <!-- COPY is owned too (2026-10-05, found converting PIECE-DOCUMENT):
       COPY-STRUCTURE copies the REPRESENTATION. On a dev-mode record that
       is one slot holding the slot table, so copy and original SHARE it
       and a setf on the copy writes the original. The record's own
       copier (COPY-<name>) is right in both modes. -->
  <pattern id="copy-structure">
    <rule context="call[@name = 'COPY-STRUCTURE'][$opted-in]">
      <report id="copy-structure" test="true()">COPY-STRUCTURE in <value-of
        select="(ancestor::*[@name][starts-with(local-name(), 'def')])[last()]/@name"/>:
        use the record's own copier — in dev mode COPY-STRUCTURE shares the slot table.</report>
    </rule>
  </pattern>
</schema>
