<!-- made: ai-drafted -->
<!-- audience: user -->
<!-- internal record of 2026-12-11; decisions of 2026-12-11, 2026-12-11, 2026-12-11; the design is internal record of 2026-12-11 -->
# The compilation report: what the XSLT compiler decided about your stylesheet

When this engine compiles a stylesheet it works out, for every template, function,
variable and mode, who may see it, which global variables it reads, and how far each
template rule reaches into its input. Usually you only see the result of that work: a
stylesheet that runs, or the first error. The **compilation report** keeps it, as an
XML document you can read, query, compare between versions of your code, and check
against limits you set yourself.

The report is optional. It is in its own system, `cl-xml-vocabularies/compilation-report`;
loading it changes nothing until you ask for a report, and a compilation without one
costs what it always did.

## Asking for a report

```lisp
(asdf:load-system "cl-xml-vocabularies/compilation-report")

(multiple-value-bind (compiled report)
    (cl-xml-vocabularies/compilation-report:compile-with-report
     (cl-xml-vocabularies/xslt:parse-stylesheet-file "main.xsl")
     :module "main.xsl")
  ;; COMPILED is the stylesheet, exactly as COMPILE-STYLESHEET gives it
  ;; (NIL when it does not compile); REPORT is the report's text.
  (write-string report))
```

`:module` is the name the report gives the stylesheet; use a path relative to your
project, so that the report does not depend on where the project is checked out.
`:engine` puts a label of your choice (a commit, a build number) on the report's root.

## What a report says

A report is a document in the namespace `urn:cl-xml-vocabularies:compilation-report`.
Its grammar is `src/compilation-report/compilation-report.rnc`, so a report can be
validated before anything reads it. For a stylesheet that compiles, it lists:

- **Components.** Every template, function, variable, parameter, attribute set and mode
  the package has, with its **visibility** (public, private, final, abstract or
  hidden), the visibility you **declared** when you wrote one, and its **source**:
  `local`, `override`, or `used:NAME` for a component that came from a package you use.
  These are the rules of XSLT 3.0 section 3.5.3.1, "Visibility of Components".
- **Rules.** Every template rule, with its mode and match pattern, its **posture** and
  its **sweep** (XSLT 3.0 sections 19.4 and 19.6). The sweep says how far the rule
  reaches into the document it is processing: `motionless`, `consuming` (it reads its
  input once, in order), or `free-ranging` (it may look anywhere).
- **What each body reads.** For each rule, named template, function and global variable,
  the global variables and parameters it refers to (XSLT 3.0 section 9.9, "Scope of
  Variables").

For a stylesheet that does **not** compile, the report lists every static error the
engine finds in it, not only the first.

### Streaming: declared, or "what if"

XSLT 3.0 lets you declare a mode streamable, and the compiler then checks that each of
its rules can be streamed. The report gives the posture and sweep of **every** rule,
and says which kind of answer it is:

- `asked="declared"`: the rule is in a mode you declared streamable. The compiler judged
  it, and the value is its judgment.
- `asked="hypothetical"`: nobody declared it streamable. The value is what the rule
  would be if you did. A hypothetical `free-ranging` is a measurement, not an error: the
  stylesheet compiles and runs exactly as before. It tells you which rules you would
  have to change before you could stream them.

```xml
<rule mode="#unnamed" match="chapter" asked="hypothetical" posture="grounded" sweep="free-ranging">
  <reads name="Q{}glossary"/>
</rule>
```

### The same program, the same report

Two reports of an unchanged stylesheet are identical, byte for byte. Every list is
sorted by the names of what it holds, never by the order of the declarations in your
files, and nothing in the body depends on the run (no times, no sizes). So a plain
`diff` of this week's report against last week's shows only what changed in your code:
a template that started reading two more global variables, a function that became
public.

## Limits: a reference, and the check

You can write down what you allow, per part of your code, in a **reference**: a small
document in the namespace `urn:cl-xml-vocabularies:compilation-reference` (grammar:
`src/compilation-report/reference.rnc`).

```xml
<reference xmlns="urn:cl-xml-vocabularies:compilation-reference" version="0.1">
  <limit aspect="globals-read" max="3"/>
  <subsystem name="rendering" module="xsl/render/">
    <limit aspect="sweep" max="consuming"/>
    <limit aspect="globals-read" max="1"/>
  </subsystem>
</reference>
```

There are three aspects: `public-components` (how many components a package may make
public, final or abstract), `globals-read` (how many global variables one component may
read) and `sweep` (how far a rule may reach: motionless, consuming, free-ranging). A
subsystem selects packages by module path (`module`) or by package name (`package`).

**A subsystem may tighten its parent's limits, never loosen them.** This is how XSLT
treats visibility: a package that uses another may make a component less visible, never
more. A reference that breaks the rule does not load, and the error names the limit:

```
The reference does not load: subsystem "rendering"'s limit globals-read max="5" is
looser than the reference root's globals-read max="3". ...
```

This rule is a starting point. It may be relaxed if real references show it to be too
strict.

The **check** compares a report with a reference. It is itself an XSLT stylesheet
(`src/compilation-report/check.xsl`), run by this engine:

```lisp
(cl-xml-vocabularies/compilation-report:check-report report #p"reference.xml")
```

It answers with **observations**: for each limit in force on each part of your code,
what was observed and whether it is `above` or `within` the limit. It never says pass
or fail. Whether something above a limit matters is your decision; the check only makes
sure you can see it.

## What the report does not say yet

- which rule of the specification produced each value (the report names the section
  for each kind of value instead);
- anything about XQuery modules;
- the cost of compiling: that is measured separately, never in the report.
