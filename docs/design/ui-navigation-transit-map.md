<!-- made: ai-drafted -->
<!-- audience: contributor -->
# A transit map of a UI's navigation

A UI's navigation drawn the way the engine's architecture is drawn on the
perception dashboard: journeys as lines, screens as stations. Any station
opens its screen, filled with the smallest data that reaches it. Then a
look at what a third dimension would add, and a costed prototype for
Apple Vision Pro (not built).

Everything below is in `tools/navigation/`:

- the booking form;
- its navigation chart;
- its journeys and scripted sessions;
- the grammar;
- the stylesheets that derive, solve, check and draw;
- `render.lisp`, which runs them all in a cold image of this tree:
  `(navigation-render:render :out "DIR/")`.

## 1. The two-dimensional result

### The mapping, as tested

| transit map | UI navigation | where it comes from |
|---|---|---|
| station | an **atomic** SCXML state: one screen | the chart |
| area (no transit name) | a **compound** state; its transitions apply on every screen inside it | the chart |
| line | a **journey**: what a user means to do, as a sequence of stops | the journeys document |
| interchange | a screen on two or more journeys | derived |
| signal | a hop whose transition has a guard | the chart |
| tunnel | how often a transition was taken | a run trace, and nothing else |

The proposed mapping needed one correction. "Station = an SCXML state" holds
only for **atomic** states. A compound state is not a screen; it is an
area whose transitions every screen inside it has. In the booking chart, a
"home" button that works from anywhere is one transition on the area
`app`.

Two smaller points:

- **Tunnels need a trace.** They come only from the chart's own run trace
  (`scxml-trace.rnc`), joined to the chart by the build order the engine's
  reader gives each element. One transition in every trace belongs to no
  element: the document's initial transition, which the reader builds
  itself. The map reports it apart, rather than as unknown.
- **The tunnels are only as real as the sessions.** Here they come from
  five scripted sessions (`booking.sessions.xml`), not analytics.

The booking chart gives:

- 15 screens, 3 journeys (book, change, cancel), and one area;
- 8 interchanges: home on all three journeys, seven screens on two;
- one screen on no journey (help);
- 16 guarded transitions;
- 9 of 34 transitions that the sessions never took.

### Where journeys live: a document of their own

Journeys are kept beside the chart (`booking.journeys.xml`), not inside the
SCXML under our own namespace:

- **They say different things.** The chart says what *may* happen; a
  journey says what a user *means* to do.
- **One chart can carry several journey sets:** per persona, per device, or
  learned from use.
- **The chart stays plain SCXML** that every interpreter reads unchanged.
- **It follows the warp catalogue.** Its `dita-map-navigation` entry keeps
  the map beside the statechart in the same way.

This was a choice, not a constraint. The engine's SCXML reader ignores
foreign-namespace children and attributes; a chart carrying them reads and
runs as one without them.

The price is that the two documents can drift, so their join is a check:

- every stop must be a screen;
- every hop must be a transition, the one the chart would take (its
  selection order: the screen's own transitions in document order, then
  each area's).

### The drawing: the dashboard's, with four overrides

`nav-dashboard.xsl` imports `tools/perception/dashboard.xsl` unchanged. It
calls its two drawings as they are: across for wide screens, down for a
phone. It overrides four declarations:

- **the lines:** journeys, not specification families;
- **the stations, and their order;**
- **a line's colour;**
- **the station:** its label, its link, and the interchange threshold, which
  is two lines rather than three.

The order is the one thing the dashboard gets wrong for journeys. Its
barycentre order (by which lines a station serves) puts 49 pairs of
journey stops in the wrong order across the three journeys. A journey
order fixes that: rank by the longest path over the union of the journeys'
hops, then by the first appearance. It puts 0 out of order.

When journeys disagree about an order, their union has a cycle and there is
no such order. The map says so (`ordered="false"`) rather than drawing one.

The pages are read-only like the dashboard's: no script, no form control,
no event handler, no fixed width over 360 px. Each page renders to the
same bytes twice.

### Poking around: a screen opened with its witness

Each station page shows four things:

- **the screen** itself;
- **the buttons** that leave it, open or closed under the data;
- **the statechart around it**, exactly: every transition in and out, with
  its guard, in selection order;
- **the witness:** the data that brings a user there.

The screen is the scene target's own scene of the form, drawn as a
thumbnail from the headless player's fold.

**The witness.** It is the smallest instance of the form that reaches the
screen from the start: fewest leaves changed from the form's initial
instance, each the first value, in a fixed order, that satisfies the
guards. `solve-witness.xsl` computes it from the guards alone. The engine
parses each guard (the XForms compiler's `xfc:xqueryx` lends the engine's
XPath parser to a stylesheet) and the stylesheet reads the XQueryX.

**What it solves.** Formulas (and, or, not) over atoms that compare one
instance leaf with literals:

- `=`, `!=`, `<`, `<=`, `>`, `>=` on a leaf, on its string or
  normalize-space, or on number() of it;
- string-length against a literal;
- membership in a literal sequence;
- `contains` with a literal;
- `=` or `!=` between two leaves.

**What it refuses, by name.** Regular expressions, arithmetic, any other
function, predicates and other axes, variables, and a bare path used as an
existence test. The booking chart's last screen is refused: its guard calls
`matches()`. Nothing is guessed.

**What it respects:**

- **SCXML's priority.** Taking a transition requires every earlier
  transition on the same event to be closed.
- **What the chart writes.** A leaf the chart assigns (the current screen,
  the signed-in flag, the status) is decided on the path, never set by the
  witness. So "my bookings" is reached through sign-in, not by a witness
  that sets the signed-in flag.
- **The form's own rules.** A bind's constraint must hold, and a bind's
  `xs:integer` type gives integers.

**The engine confirms each witness twice.** The chart is started on a
fresh form holding the witness and driven along the path. Each guard is
read by the chart's own data model before its event is sent, and the
chart must stand in the screen at the end. For the booking chart, 14 of
14 witnesses were confirmed and 25 of 25 guards held.

**Smallest is not plausible.** The email that signs in is `@`, and the card
is sixteen `a`s. Plausible data would need examples, which is a different
tool.

**The witnesses found two holes in the chart**, and nothing else did:

- **A trip can be paid for without a traveller name.** The fare screen sends
  anyone with a booking reference straight to payment, and a reference is
  data a user can supply.
- **The change-dates screen can be reached without signing in.** The
  results screen's back button goes there whenever a reference is set.

A map of the journeys cannot show either: both are paths on no journey.
Opening the deepest screen (confirmation) shows the first hole directly: a
booked confirmation with an empty traveller.

### The checks

`check-navigation.xsl` reports observations, not verdicts, as the
perception dashboard's checks do:

- **no journey:** screens on no journey;
- **unreachable:** screens the start cannot reach (from the chart's
  structure, guards set aside);
- **dead end:** screens with no way back to the start;
- **too long:** journeys over the journeys document's `max-stops`;
- **never holds:** guards no data can make hold, given the form's
  constraints and what the chart writes. A guard outside the solvable class
  is listed apart as **unknown**, never as "never";
- **join:** the journeys' join to the chart.

On the booking chart:

- help is on no journey;
- the change journey has 9 stops against a limit of 8;
- the cancel confirmation's guard is unknown.

Each check was tested with a planted fault, and each plant moved its own
check and no other.

### Limits, stated

The witness search:

- uses simple paths only. A screen reachable only by visiting one twice is
  refused;
- matches events by whole name, not by SCXML's prefix matching.

The map leaves out what it cannot draw:

- parallel regions;
- history;
- eventless transitions.

A chart that has them is marked as such.

**A scene-target behaviour.** In the scene, a control inside a hidden
(non-relevant) group is itself marked visible. A player that applied SVG's
`visibility` literally would show it. The thumbnails treat a hidden
ancestor as hiding everything inside it.

## 2. The third dimension

The test applied here: a third spatial axis earns its place only when it
carries a variable that two dimensions would otherwise fold into crossings,
colour or overplotting. It must also come with a way for the viewer to move,
because depth hides things.

Visualization guidance has long argued against unjustified 3D; the phrase
is close to a rule of thumb in Tamara Munzner's *Visualization Analysis and
Design* (2014). That attribution is **unverified**: it is from memory, and
could not be checked in this work.

The transit map itself, tilted into perspective, fails this test. A map
read from above gains nothing from depth.

### Axes worth having

1. **Layers: model, navigation, screens.** Three stacked planes:
   - at the bottom, the form's instance (its leaves);
   - in the middle, the transit map;
   - on top, the screens, standing above their stations.

   Vertical pins join each signal to the leaves its guard reads, and each
   screen's controls to the leaves they show. In two dimensions this is a
   bipartite relation between two graphs, drawn with crossing lines or
   split onto another page, as the station page now does. It is the
   strongest case, because the relation the witnesses depend on (guard to
   leaf) becomes visible all at once. Moving a leaf would show at once which
   signals it controls. Turning a pin red where the witness changed a leaf
   would show at once why a screen is reachable.

2. **Devices: one plane per device.** The same chart with a phone, a
   tablet and a headset each drawing different screens and journeys. Planes
   aligned vertically show which screen exists where, and where one device's
   journey takes a shortcut another lacks. This is worth having once two
   devices really differ; until then, small multiples in two dimensions do
   the same.

3. **SCXML parallel regions as planes.** Orthogonal regions make a product
   state space that a flat map cannot show; it shows only one station at a
   time. One plane per region, with the current configuration as one lit
   station on each plane, draws the product without enumerating it. This is
   the axis the two-dimensional map is missing today: charts with parallel
   regions are marked, not drawn. The booking chart has none.

4. **Screens at real size, walked along a line.** In an immersive space, a
   journey becomes a path the viewer walks. At each stop stands the screen
   at its real size, from the scene target, filled with the station's
   witness. Real size makes legibility and touch-target size checkable by
   eye. The claim that walking a sequence helps the viewer remember it is
   **unverified**.

### Not worth having

- **Depth for rank or order.** The across and down drawings already carry
  rank.
- **Height for tunnel weight.** Line width does that without occlusion.
- **A rotating globe of states.**
- **Depth for compound-state nesting.** Areas read as regions in two
  dimensions; the catalogue's pseudo-3D-SVG entry is the cheaper way to
  suggest depth for hierarchy.

### X3D as the view model, translated per platform

The scene target already takes X3D's pointing-device sensors as its gesture
vocabulary, as a view model and never as a renderer
(`xforms/src/scene-sensors.lisp`; ISO/IEC 19775-1:2023 clause 20). The three-dimensional map would extend the same
idea: describe it once, in X3D terms, then translate it to each platform.

- **Stations and screens:** Transforms with Shapes.
- **Lines:** extrusions through the stations' points.
- **Layers:** Transforms offset along the vertical axis.
- **Opening a station:** a TouchSensor.
- **Pulling the layers apart or sliding along a line:** a PlaneSensor.
- **On visionOS:** the description becomes RealityKit entities and
  gestures.
- **On the web:** WebXR. The warp catalogue names it as the comparison.

It would be derived from `map.xml` by one more stylesheet, as the
two-dimensional drawing is.

A sketch of the shape. It is not validated against any X3D schema; whether
X3D's XML encoding has a namespace to mirror is the catalogue's open gap.

```xml
<Scene>
  <Transform DEF="layer-navigation" translation="0 1 0">
    <Transform DEF="station-confirmation" translation="9 0 0">
      <TouchSensor DEF="open-confirmation" description="open confirmation"/>
      <Shape><Sphere radius="0.08"/></Shape>
    </Transform>
    <!-- one Extrusion per journey through its stations' translations -->
  </Transform>
  <Transform DEF="layer-model" translation="0 0 0"><!-- one marker per instance leaf --></Transform>
  <Transform DEF="layer-screens" translation="0 2 0"><!-- one quad per screen, its scene as texture --></Transform>
</Scene>
```

### A visionOS prototype, costed (not built)

**Target.** The maintainer's Apple Vision Pro, developed on the development Mac,
which has the visionOS 27.2 SDK and simulator. The platform's API is named
here from memory, not checked against the 27.2 SDK:

- SwiftUI windows, volumes and immersive spaces;
- RealityKit entities;
- spatial tap and drag gestures.

| stage | what | estimate |
|---|---|---|
| 0 | `nav-x3d.xsl`: `map.xml` to the X3D-shaped description above, from the same layout as the two-dimensional drawing | ½ day |
| 1 | A Swift package that reads the description into RealityKit entities in a volumetric window; stations, lines, labels; the simulator first | 1½–2 days |
| 2 | Tap a station (the TouchSensor's semantics) to open a window with its station page. The generated HTML in a web view first, the native thumbnail later | 1 day |
| 3 | The model layer and its pins; a drag (the PlaneSensor) pulls the layers apart | 1 day |
| 4 | An immersive walk: one journey's screens at real size along a path, each with its witness; trial on the device | 2 days |

Stages 0 to 2, about 3 days, already give a map you can tap in space. All
five stages come to about 6 to 8 working days, plus device provisioning and
signing. These are estimates, not measurements.

**What makes it cheaper:**

- The map, witnesses, scenes and checks already exist as XML. The Swift side
  reads and draws; it decides nothing.

**What makes it dearer:**

- There is no Swift scene player in this tree. The catalogue records an
  iPad player on an unmerged branch elsewhere. Stage 4's screens would at
  first be textures of the HTML thumbnails, not live scenes.
- Text legibility at distance is unknown until tried.
- The simulator's stand-in for hands and eyes is not the device. That is a
  claim from memory, unverified.

**What it would test.** Before stage 3, register the question the third
dimension is for. Does a reviewer find which data gates a screen faster in
the layered view than on the two-dimensional station page? Then measure it.

## 3. References

- SCXML 1.0, W3C Recommendation, 1 September 2015 (`specs/scxml-rec20150901.xml`).
- XForms 1.1; the project's scene target (`docs/backlog/xforms-scene.xhtml`,
  `xforms/data/scene-delta.rnc`).
- ISO/IEC 19775-1:2023, X3D Part 1, clause 20 (as cited in
  `xforms/src/scene-sensors.lisp`).
- D. Harel, "Statecharts: a visual formalism for complex systems", Science of
  Computer Programming 8 (1987), as cited in the warp catalogue's
  statechart-diagrams entry.
- T. Munzner, *Visualization Analysis and Design* (2014): **unverified** here,
  cited from memory for the guidance against unjustified 3D.
