# xforms/ — XForms on cl-xml-vocabularies

XForms 1.1 lives in this repository but is not part of the engine.
David's decision of 2026-10-15:

> while we use the umbrella xml-vocabularies I think we can keep xforms in
> the same repository but we should bear in mind that we may wish to separate
> it later so xforms/

So this directory is laid out as if it were already a repository of its
own. It has its own system definition, it depends on the engine, and the
engine does not depend on it.

## What is here

| path | what |
|---|---|
| `cl-xml-vocabularies-xforms.asd` | Two systems. `cl-xml-vocabularies-xforms` is the XForms code. `cl-xml-vocabularies-xforms/test` holds its suites. |
| `src/` | Lisp. Package `cl-xml-vocabularies-xforms`, which holds the XForms compiler's extension functions, the `xfc:` provider (XL2), the compiler's door, and the in-process FormModel (XF1). |
| `xsl/` | The compiler's XSLT 3.0 stylesheets (Q4, `docs/backlog/xforms-compiler.xhtml` §F7). |
| `emit/` | The emitters, which read the compiled-form IR and are target-specific, so they are not among the compiler's modules. `appkit.xsl` is the AppKit `.xib` emitter's first slice (Q8; XI2, issue #17), and `appkit-manifest.rnc` is the grammar of the class manifest it writes beside the `.xib`. `swiftui.xsl` and `html.xsl` are the SwiftUI and HTML emitters. Their state layers came first (intel-fe E1): pending is distinct from invalid in every target, read from `src/form-targets.lisp`'s per-control state, and checked by `data/emitter-validity-rules.sch`. `swiftui.xsl` emits every control (intel-xsw X1), bound live to a `FormController` protocol through an `ObservableObject` store: the model's feed in (`control-state-lines`, `form-structure-lines`), the user's actions out (`form-controller-action` performs them on the in-process model). `html.xsl` emits every control as native HTML5 (intel-xsw X2): a repeat as a `<template>` its feed client makes items from, a switch's cases as hidden sections, labels and ARIA for pending, invalid and hints; written by the XHTML method as polyglot markup, which the engine's HTML5 parser reads to the same tree as its XML parser; `xformsConnect` sends the user's actions to the same controller protocol. Each emitter also reports on itself (`conformance`), and `src/conformance.lisp` generates from those reports the control × target table in the design note's §4.6 (intel-xsw X3), held by `data/conformance-floor.sexp`. `uikit.xsl` (2026-10-22) emits an iOS storyboard for selvedge-remote, which serves the FormModel to its clients: every view is bound by SelvedgeRemote's runtime attributes and every class is SelvedgeRemote's, so a client loads a form's storyboard live, with no app build (`emit-uikit`; pinned by `test/xuk1-uikit-emitter.lisp`). It reports on itself like the others, but is not yet a column of the conformance table. |
| `emit/form-layout.xsl`, `emit/preflight.xsl`, `emit/pager.xsl`, `src/layout.lisp`, `data/layout-metrics.xml` | Layout before a form reaches a device (2026-12-15). `form-layout.xsl` picks each control's row style for every emitter: the value beside its label when the value is short, the label above it when the value is long; the author's `xfl:above` or `xfl:beside` appearance wins (namespace `urn:cl-xml-vocabularies:xforms-layout`). It is a presentation choice, so the IR does not change. `preflight.xsl` estimates the content height for each device class and orientation from the compiled form and `data/layout-metrics.xml`. That table is data (grammar `layout-metrics.rnc`): each value names its source, and a device's report can overlay it. The estimate also names the controls below the fold, and the controls a keyboard covers when a given field is focused (`estimate-layout`, `controls-below-fold`, `controls-under-keyboard`). When a form overflows, `fit-form` pages it: `pager.xsl` turns its outermost group into steps (a switch of cases with Next and Back), and the model is not touched. If the author declared `xfl:scroll` instead, the form is not paged and a warning names each device class and its hidden controls. The OpenUI layer's `fit-translation` puts the same verdict on a translation, and with `:on-overflow :refuse` it becomes a refusal. Pinned by `test/xpl1-preflight-layout.lisp` and OU1's fit cells. |
| `test/` | The suites, package `cl-xml-vocabularies-xforms/test`: the separation guard and the XForms pins. |
| `data/` | Catalogues and their schemas, e.g. the XForms 1.1 model-level test-case catalogue (Q5) and its gate booking (XF2). |
| `tools/` | Scripts that use the XForms system, e.g. the Q5 catalogue runner. |

Specifications are **not** here. They stay in the repository's shared
registry, `specs/` (`specs/xforms-rec11.xml`, `specs/xforms-20.xml`), and
the spec-cohesion registry gives them the keys `:xforms-11` and
`:xforms-20`. The engine's suites cite many specifications from one place,
and XForms is one of them.

External test corpora, such as the W3C XForms 1.1 test suite, are cached
the way the engine's corpora are: `data/corpora.sexp`, read by
`tools/corpus-cache.lisp`. That manifest is a list of what can be cached;
it is not a dependency of the engine.

## How to run it

The system is found the way every system in this repository is found.
Each play worktree, gate and tool script pins
`CL_SOURCE_REGISTRY="$TREE//:"`, and the trailing `//` makes the search
recursive. Quicklisp's local-projects also indexes nested `.asd` files. No
path to this directory is written anywhere.

```lisp
(asdf:load-system "cl-xml-vocabularies-xforms/test")
(cl-xml-vocabularies-xforms/test:run-xforms-tests)   ; => (values pass fail)
```

The XForms 1.1 model-level catalogue (Q5) is run on the in-process FormModel
(below) by its runner. That needs the optional corpus `xforms11-tests`, which
`tools/corpus.sh fill` caches and `tools/corpus.sh verify xforms11-tests`
re-hashes:

```lisp
(load "xforms/tools/xforms11-runner.lisp")
(xforms11-runner:run)   ; coverage, fidelity to the suite's text, per-chapter counts
```

Each case's verdict is booked in `data/xforms11-model-gate.sexp`, measured,
with a hand-written cause for each case that does not pass. The xforms suite
judges a run against it the way the 4.0 gates judge theirs: any difference
is red, and a booked failure that passes is stale. On a host without the
corpus the suite says the ratchet did not run.

**The in-process FormModel** (`src/form-model.lisp`, `form-functions.lisp`,
`form-events.lisp`, `form-actions.lisp`; XF1, 2026-10-17) is the design
note's section 2.1 contract over `xml-text` instances: read, write, perform,
validate and the change feed. It runs the XForms 1.1 processing model by its
text:
- initialization;
- the deferred update and its flags;
- rebuild / recalculate / revalidate / refresh, recalculating over the
  COMPILED graph (the IR's reads, edges and cycle warnings, never
  re-derived);
- the inheritance rules;
- the actions as the IR's data;
- each edit of instance data through the engine's `dom:apply-change`
  (`src/dom/change.lisp`, internal record of 2026-12-03), the layer XQuery Update stands on; the
  change feed's batch is built from the change records it answers;
- an insert's clones given `xsd:ID` values no other node of the form holds
  (`src/form-ids.lisp`, XForms 1.1 §10.3);
- the XForms function library, bound only inside its own evaluations.

A bind whose lens is not `xml-text` is refused with `lens-refused`. The
IR carries no instance content, so initial instance data is read from the
source form through one door, `initial-instance-document`. There is no
code-dom, no remote model and no shared undo; those are Q6.

```lisp
(let ((fm (cl-xml-vocabularies-xforms:make-form-model form-document)))
  (cl-xml-vocabularies-xforms:form-model-activate fm :label "Go")
  (cl-xml-vocabularies-xforms:form-model-value fm "bind-key"))
```

The compiler (Q4) is XSLT 3.0 in `xsl/`. `xfc-compile.xsl` runs the passes:
read, normalize, depend and graph over the model, then ui over the form's
controls and containers (`ui.xsl`), then the actions and their XML Events
listeners with what each writes and which binds that can dirty
(`actions.xsl`), every element's binding resolved by one owner,
`binding.xsl` (XForms 1.1 §7.2), and stamps the IR with the source form's
hash and the compiler's (`hash.xsl`). Two choices each have one seam: a
bind's ValueLens (`lens.xsl`: the author declares it on the bind as the
foreign attribute `xfc:lens="xml-text|cl-string|cl-symbol"` in the
compiler's namespace, absent `xml-text`; any other value, or the attribute
on an element other than a bind outside instance data, halts the compile on
`xfc:lens-exception`) and a control's presentation hints (`hints.xsl`,
XForms 1.1's `appearance` and `inputmode` only, each `layer="effects"`).

The three layers (David, 2026-10-17): **truth** is the model (instances,
binds, MIPs, calculations, actions' writes); **declared effects** are the
target-neutral presentation structure the form declares, the IR's hints and
only they; the **substrate** is a target's look and feel, never in the IR.
A substrate is a per-target document (`xsl/substrate.rnc`; an example for
the html target is `substrate/html.xml`, styling `substrate/html-form.xhtml`,
and `substrate/html-override.xml` extends it). It names IR elements by key,
control kind, declared effect or model state, and attaches the target's own
declarations to them. It carries no binding, expression, MIP, action or hint,
so it can never change truth or a declared effect. The compiler never reads
one. An author overrides a declared effect in the form; an integrator
overrides the substrate in a substrate document, without recompiling. Its output is the compiled-form IR,
whose grammar is `xsl/compiled-form.rnc`. Any XSLT 3.0 processor can run
it, given either `xfc:xqueryx` or a sidecar (`$sidecar`). On this engine:

```lisp
(cl-xml-vocabularies-xforms:compile-form form-document)   ; => the IR, a document
```

`run-xforms-tests` is the gate's one XForms suite. Its label is `xforms` in
`tools/verify-everything.lisp`, `data/gate-roster.sexp` and
`data/gate-shards.sexp`.

## The separation rule

These three rules keep "separable later" true. `xforms/test/separation.lisp`
checks all three, and it runs inside the `xforms` suite.

1. **The engine names no XForms.** No component file of an engine system
   may contain any of the following:
   - an `xfc` symbol or prefix;
   - the xfc namespace URI;
   - a path into `xforms/`;
   - this directory's system or package names;
   - a symbol named for XForms.

   An engine system is any system defined in `cl-xml-vocabularies.asd`.
   The guard reads files through the code DOM, so it can tell a symbol from
   a string or a comment, and a word inside another word is not a hit. Two
   things are allowed: a spec citation such as "XForms 1.1 §7.5" in a
   comment, docstring or registry title, and the registry's two spec keys.
   No engine system may depend on an XForms system (sm:'s system graph).
2. **XForms lives under `xforms/`.** Every component of an XForms system
   must be a file under this directory, and none may be missing (sm:'s
   component lists).
3. **One entry.** The gate file may name XForms in code only inside the one
   form that loads `cl-xml-vocabularies-xforms/test` and runs the suite
   `xforms`. The roster may list only that one suite.

An image that never loads this system has no `xfc:` functions. The engine
keeps only the generic parts:

- the XQueryX emitter;
- the declared-function provider channel
  (`register-declared-function-provider`, `resolve-declared-function` in
  `src/eval/eval.lisp`), which any system can register a provider with;
- the optional-extension function channel
  (`register-extension-function-provider`, `resolve-extension-function`),
  asked only once a call has resolved to no built-in.

Loading `cl-xml-vocabularies-xforms` registers the `:xfc` provider on the
optional-extension channel. It sat on the declared channel until 2026-10-25,
where every built-in call paid a turn for it
(`internal record of 2026-10-24`).

### What separating would still take

The XForms code reaches some engine internals with `pkg::name`. They are
listed beside the code that uses them, in `xforms/src/`. Before the
directory moves out, the engine would have to export each one, or XForms
would have to stop using it. The XForms test package also imports the
engine test harness by name (`check`, `report`, the reader-cell helpers).
That list, in `xforms/test/package.lisp`, is exactly what a separated
XForms would have to take with it.
