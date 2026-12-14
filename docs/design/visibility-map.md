<!-- made: ai-drafted -->
<!-- audience: contributor -->
# A visibility map over Common Lisp source, with finality that is earned

A design note. Nothing is built yet. Where the map lives, and the vocabulary it uses, are questions for the project's maintainer, and they will be answered before anything is built.

## The maintainer's words

- "I'm speculating that the scoping and visibility design of XPath 3.1 and XSLT3.0, 4.0 are probably about managing complexity as its main concern. CL being an older standard doesn't have that built in but I'm wondering if it could be added as a layer analogous to a ditiamap notwithstanding our existing tools can probably do the required work just that the fields language has evolved to talk about accessibility and visibility. Such a layer would probably aid in any porting effort in either direction"
- "The Goodhart connection is real and there would always be a risk but systems that evolve to solve real world problems are a good place to start. I'm guessing for example from the term 'final' that there would be a need to crystallise interfaces as systems become a dependencies that other relied on"
- "yes, pass it to the coordinator"

## The idea

1. **A map, not an edit.** A visibility map is a separate document that sits over the Common Lisp source, as a DITA map sits over its topics. For each subsystem it declares the entry points, and it marks each component public, private, final, abstract or hidden, using the vocabulary of XSLT 3.0 packages. XSLT's rule carries over too: `xsl:accept` can only narrow a component's visibility, never widen it, and the engine's compilation report already refuses a reference that would loosen a limit. Common Lisp packages give only exported or not exported, and `::` gets past even that. Common Lisp has no final, no abstract and no subsystem boundary.
2. **Checking it needs no new tools.** The call graph gives the callers that come from other packages. The source map gives each definition and each redefinition. The census of the complexity-band splits gives each function's scope. The map is the reference, the compilation report is the observation, and the difference between them is the signal. One way to check it: the code DOM expresses the code as XML, and the engine's own XSLT package-visibility checking judges it. That is the computation of scope and visibility that the engine already does.
3. **Porting, in both directions.** Rust has `pub`, `pub(crate)` and private. Swift has `open`, `public`, `internal`, `fileprivate`, `private`, `final` and `@frozen`, and Swift's open and public map onto XSLT's public and final. A shared map carries the intended visibility out to a port and back again. Today the port guesses it going out, and it is lost coming back.
4. **Finality is earned.** A component starts private, where it is free to change. It becomes public once code outside its subsystem uses it, and final once enough depends on it. Evidence promotes a component (the call graph showing callers from other subsystems), not a decree made at design time. This states Hyrum's law outright. The Rust port already re-pins its whole generated export as one unit, which is one instance of it. It runs parallel to the project's rule for hardening a record type, from a class to a record to a structure.
5. **A guard against Goodhart's law.** The map records boundaries that have been found: the subsystem candidates and containment test from the complexity census, and the dependence actually observed. It must not invent boundaries that the code is then bent to fit.

## Next

- Fold the map into the compilation report's design, as a slot for a reference map to compare against. The report's reference document is already the XSLT half of this.
- Ask the maintainer, on its own, where the map lives and in what vocabulary.
- The published work behind this note (scope analysis, coupling metrics, architecture conformance checking, and reversal theory as an analogy) is gathered in the [reading list](scope-reading-list.md).
- A prototype system design built on this note, which asks whether limits set from above, doors, type evidence at doors, earned finality and deployment profiles make one architecture, is [Perception, frames and earned finality](perception-and-frames.md).

## Budgets: a tight one for commitments, a generous one for exploring

The maintainer's reading of reversal theory's two modes, verbatim (decision of 2026-12-11):

- "My reading on telic vs paratelic is that telic mode puts a tight constraint on use of resources where as you need a generous helping to play"

It came out of an earlier observation of the maintainer's, made when asking for the [reading list](scope-reading-list.md), that static and dynamic concerns "tend to be distinct modes that suffer when concerns are mixed" (decision of 2026-12-11).

**What the sources say.** Three published sources fit this reading:

- **Apter's protective frame.** In reversal theory, the playful (paratelic) state needs a felt margin of safety, which Apter calls a protective frame. Some later work ties the frame to the mastery state as well. M. J. Apter, *Reversal Theory: The Dynamics of Motivation, Emotion and Personality*, 2nd ed., Oneworld, 2007.
- **Surplus resources.** Animals play when they have energy and safety to spare, and play can in turn build up resources for later. G. M. Burghardt, *The Genesis of Animal Play: Testing the Limits*, MIT Press, 2005.
- **Tunnelling.** Scarcity narrows attention to the resource that is short, and other things are neglected. S. Mullainathan and E. Shafir, *Scarcity: Why Having Too Little Means So Much*, Times Books, 2013.

Only the first of these is among the entries checked for the reading list; the other two citations have not been checked against a bibliographic source. None of the three is about code. Applying them to code is an analogy, and the reading list says so: reversal theory gives a lens here, not evidence.

**Where each budget shows up in code.**

- **A tight budget.** Commitments that can be checked: final components, streaming in bounded memory, narrow visibility, and values passed explicitly as parameters.
- **A generous budget.** Room to explore before the need is known: global variables visible everywhere, late binding, and wide visibility.

**What the map watches for: mixing the two budgets in the wrong place.** There are two kinds:

1. **Slack inside a commitment.** A final or streamed component that still draws on the generous pool, such as a global it reads. This one is a defect.
2. **Committing too early.** Tightening code that is still being explored, so that finality comes before any evidence. This one is premature.

**How finality fits.** Earned finality is the switch from one mode to the other. Code starts with a generous budget, and evidence of what depends on it tightens it. The map and the compilation report show each region's declared budget beside what the region actually uses. They report what they observe; they never pass or fail a region.

**Measured evidence.** A measurement of the engine's subsystems found two things:

- What separates a subsystem from the code around it is the state it owns, which is a budget of its own. The globals subsystem owns 77 state globals; the path planner owns 6.
- Engine context is the shared generous pool, and it is meant to cross boundaries.

## The map as a scaffold for instrumentation, and modes as a systems principle

The maintainer's words, verbatim (decision of 2026-12-12):

- "The visibility map would probably be good as a scaffold for instrumentation which could be designed to watch for different things for example when dynamic typing is used collect evidence for a more telic direction"
- "I'm thinking in reversal theory that telic is very sensitive to available resources and system pressure whereas paratelic resource allowances are generous. I'm thinking that there might be a general systems principle involved here and even if we were to look at nature you might find the split with genetic deteriminism on the telic side and neurology and learning on the paratelic"
- "Nature wouldn't have a clear line but reality is the final arbiter - early computers with few resources had to be very protective and disciplined with there programming (thinking of NASA's programming rules again) and the same would be true of biological computation. Humans,  crows,  and dolphins have systems that have resources to spare wheras an ant would likely need a more specified OS"

**Instrumentation at the doors.** The map's doors say where to watch. Where code is dynamically typed, a public or final door can record the types that actually pass through it, and that record is evidence for declaring a type. The lifecycle follows finality: private code is loose and little watched; at a public door the types are watched; at a final door a type that has been observed consistently is proposed. Prior art includes type feedback in JIT compilers (V8's inline caches, Julia's specialisation), Python's MonkeyType, which records run-time types and proposes annotations, and gradual typing. The payoffs are the ports, which need the types, SBCL declarations and speed, and XSLT's `as` as the engine's own vocabulary for a type at a door. Two cautions: the evidence is only as broad as the runs that produced it, and types are proposed, never imposed.

**Two axes, not one.** Scarcity of resources pushes toward the serious, goal-driven mode, but so does the cost of a mistake. A spacecraft with memory to spare is still fully specified, because one error is fatal; NASA's rule against dynamic allocation after start-up is that mode written down.

**Level matters.** One ant is close to a fixed program; the colony adapts, because single ants are cheap to lose. Erlang has the same shape: simple processes that may fail, with the flexibility in the supervision tree above them. A system can be strict in its parts and exploratory as a whole, if the protective frame sits at the right level. The engine already has frames of this kind: limits set from above that may only tighten, play worktrees, and a development image that loads a type change warm where a release image restarts.

**Deployment profiles.** One codebase may need both modes: a generous development image and a disciplined profile for a phone or an embedded device. If limits are references set from above, the same code runs under a tight or a loose frame per deployment, and the map and the type evidence say which parts are ready for the tight one.

**How this work is run.** By periodic mining runs, until the output maps cleanly to the maintainer's own perception. The other paired states of reversal theory are flagged as possibly relevant and not yet explored. A prototype system design has been commissioned from these ideas, to say whether to keep exploring or to try an implementation. As before, everything here from reversal theory or from nature is analogy, not evidence about code.
