## Context

See proposal.md (Why). The source analysis is the owner's design note
`model-level-vertical-regrid.md` (outside this repository, produced before
the code was checked). Owner decisions on it were taken on 2026-12-30 and
are restated below as Decisions 1 to 9.

The current tree (verified for this change):

- `VerticalGridCharacteristic%build_transform`
  (`graph/characteristics/VerticalGridCharacteristic.F90`) builds a
  `VerticalColumnRegridTransform` only when both grids hold level values for
  the one shared dimension (`VerticalGrid%has_column_coordinate`, true only
  for `FixedLevelsVerticalGrid`). A model grid, or a side with no grid, is
  reported unsupported. Two basic grids of different level counts are
  incompatible.
- `VerticalColumnRegridTransform` is linear in the raw level values, uses
  one weight matrix for every column, and gives a target outside the source
  range the nearest end value with one warning per weight build.
- `ModelVerticalGrid` (`superstructure/generic/vertical/ModelVerticalGrid.F90`)
  is a level count, a direction and a map from physical dimension to the
  short name of a field exported by the component that declared the grid
  (for example `pressure: PLE`). It holds a legacy `StateRegistry` pointer
  (set in `parse_vertical_grid`) and its `get_coordinate_field` and
  `get_units` go through that registry. `matches` is true only against a
  basic grid with the same level count.
- In registry mode `VerticalGridAspect`'s `make_transform` extends the
  coordinate field to the payload's other aspects (geometry, units) through
  the registry and passes the resulting Field and its coupler to
  `VerticalRegridTransform`, which runs the coupler and rebuilds its weights
  in every `update`. Its `regrid_method` is LINEAR unless set; nothing
  outside tests sets CONSERVATIVE.
- `ExtensionResolution`'s `build_chain` binds exactly two ports per step
  (`source_field`, `destination_field`). A Transform may declare more ports
  (`TransformBase`); only the expression path
  (`GraphBuilder_ExpressionResolution_smod.F90`) binds more than two.
- The chain order for a FIELD (`ItemShapeCharacteristic%get_extension_order`)
  is geometry, then vertical grid, stagger and orientation, then
  normalization, units and typekind. So the vertical step always runs on the
  consumer's horizontal geometry, in the export's units and typekind.
- `WeightedDeltaBackTransform` (`graph/transforms/`) is horizontal only, is
  not wired into callbacks, and asserts that value and owner have the same
  level count.
- A component's geometry, and with it its vertical grid object, defaults to
  `GEOMETRY_FROM_PARENT` (`parse_geometry_spec`). In practice one component
  declares the model grid and the others share the same object.
- ExtData (`gridcomps/extdata/PrimaryExport.F90`) reads a hybrid-sigma
  file's `ak`, `bk` and surface-pressure name (`VerticalCoordinate.F90`);
  with `enable_vertical_regrid` it fails ("unsupported vertical coordinate"),
  otherwise it describes the item on a basic grid of the file's level count.

## Corrections to the source analysis

Claims of the source analysis that the code does not support:

- *A model grid carries `ak`/`bk`, a family and a storage grid id that
  includes the horizontal grid.* A `ModelVerticalGrid` holds none of these;
  its levels are named coordinate fields. `VerticalGrid%get_id` is a
  grid-manager id with no horizontal part.
- *A characteristic's `build_transform` can wire auxiliary coordinate
  inputs.* `build_chain` binds only `source_field` and `destination_field`;
  auxiliary inputs are new machinery (Decision 3).
- *"There is an existing horizontal weighted delta-back transform"* is true
  only stand-alone: nothing wires it, and it rejects differing level counts.
- *No conservative vertical remap exists.* None exists in the graph, but
  `compute_conservative_map` (`infrastructure/vertical/vertical/VerticalConservativeMap.F90`)
  exists, and so do the compiled but unused MAPL2 ports `gmap4`/PPM
  (`Eta2Eta.F90`) and `vremap_conserve_*` (`VerticalRegridConserveInterface.F90`).
  "ConservativeVerticalRegrid" is not a type in this tree; #5430 is about
  `compute_conservative_map`'s strict domain asserts.
- *Model levels "do not yet" have dynamic coordinates in MAPL3.* Registry
  mode already regrids from a model grid with the live `PLE` (linearly, in
  raw pressure); only graph mode lacks it.
- *Stagger is part of the vertical grid description.* It is its own
  characteristic (`VerticalStaggerCharacteristic`); a stagger mismatch is
  unsupported.

Legacy defects found while checking (recorded, not fixed, invariant 4):
the legacy conservative path converts the coordinate to level centers
(`compute_interpolation_matrix_`, `adjust_coords`) and then passes the
centers where `compute_conservative_map` expects layer edges; and the
CONSERVATIVE method is unreachable from YAML. Both go into the
Observations of `docs/mapl3/vertical-alignment.md`.

## Goals / Non-Goals

**Goals:**
- Graph mode regrids FIELD and VECTOR items from and to model grids, with
  explicit graph edges for every coordinate it reads.
- The consumer chooses the method, coordinate function and out-of-range
  treatment; defaults follow MAPL2 History.
- A conservative vertical delta-back operator exists and is tested, ready for
  the callback change to wire.
- ExtData hybrid-sigma files use the same step, with no ExtData-specific
  regrid code.

**Non-Goals:**
- Registry-mode behavior. `VerticalGridAspect` and `VerticalRegridTransform`
  are untouched; the new keys are ignored there (recorded in
  `docs/graph/scenario-parity.md`).
- Edge-staggered items across grids, stagger conversion, plain FIELDBUNDLE
  and VECTORBRACKET items.
- MAPL2's physics-aware below-ground extrapolation (`extrap_below_surf`),
  PPM or other higher-order remaps, monotonicity repair.
- A combined horizontal-and-vertical delta-back, and wiring the vertical
  delta-back into callbacks (callback change, task 6.5 and after).
- ExtData volume-mixing and emission flavors of MAPL2's conservative remap.

## Decisions

**1. A model grid is named coordinate fields.**
The graph keeps MAPL3's description: the grid names, per physical
dimension, a field exported by the component that declared the grid. The
graph reads only the level count, direction, dimension names and field
names from `ModelVerticalGrid`; it never calls `get_coordinate_field` or
`get_units`, which use the legacy registry (invariants 8 and 9). Units come
from the coordinate item's descriptor. To name the declaring component
without the registry, `ModelVerticalGrid` records the declaring component's
name when it is parsed (component names are unique, invariant 25).
*Alternatives:* a storage-grid characteristic with `ak`/`bk` and a
pressure-generator node (the source analysis): a second YAML surface for the
same grid and a generator the graph would have to place per grid and
geometry. Optional `ak`/`bk` on `ModelVerticalGrid` stays possible later,
for producers that compute their own pressure field; this change does not
need it (Decision 9 computes the field inside ExtData).

**2. One vertical-grid characteristic; the step follows the grid pair.**
fixed to fixed: `VerticalColumnRegridTransform` (static weights). Model on
either side: a new Transform for live coordinates (Decision 4). No
diagnostic-coordinate characteristic: a History "pressure level" output is a
consumer on a fixed-levels grid. The method, coordinate function and
out-of-range treatment are a parameter of the import side (Decision 5).
*Alternatives:* separate storage and diagnostic characteristics (the source
analysis): two steps for History, a second YAML surface, and a precedence
rule, for something a fixed-levels grid already expresses. Kept as a later
option if History needs a coordinate that is not a grid (for example theta
levels computed from other fields).

**3. A chain step may request auxiliary inputs.**
A characteristic may answer, beside its Transform, a list of requests. A
request is generic: a port name, a component name, an item short name, and
the goal characteristics the item must have when bound (for a coordinate:
the tip's geometry, the other side's units, edge stagger). It names no
characteristic kind. `build_chain` passes each request to a resolver that
GraphBuilder supplies through an abstract interface (the only layer that
may see components, invariant 8). The resolver finds the named export in
that component's graph, builds or reuses an extension chain to the goal
(the ordinary `find_or_build_extension_chain` path, so reuse and conflict
rules hold), and returns the final NodeId. `build_chain` binds the port and
adds the edge into the forward network. A request the resolver cannot
satisfy makes the step unsupported, with the request named, and the pair
ends in a connection conflict as today (invariant 27). The same mechanism is
what a vertical delta-back would use for its weights when it is wired.
*Alternatives:* GraphBuilder places coordinate-generator nodes per grid
(breaks invariant 10, or needs a registry as large as this); the Transform
pulls its coordinates at compute, as legacy does (hidden dependency,
invisible to freeze and visualization).
*Strain:* GraphBuilder's resolver learns nothing about vertical grids, but
`ModelVerticalGrid` gains a component name, and a characteristic now states
which component's item it needs. This is the first time a characteristic
reaches outside its own item; review must keep requests generic.

**4. A live-coordinate regrid Transform beside the static one.**
A new Transform with ports `source_field`, `destination_field`, and optional
`source_coordinate` and `destination_coordinate` (bound when that side is a
model grid; a fixed side uses its grid's levels). It rebuilds per-column
weights at every compute: compute runs only when an input changed
(`TransformGraphNode%needs_execution`), and the coordinate changes every
step in practice. Linear weights use level centers: the mean of the two
edges in pressure, then the coordinate function (MAPL2's
`log(0.5*(p(k)+p(k+1)))`). Conservative weights use edges on both sides; a
fixed-levels side has no edges, so conservative with a fixed side is
unsupported at connect. Field and VECTOR, R4 and R8 (coordinates widened).
The column kernels are pure procedures shared with the static Transform.
*Alternatives:* extend `VerticalColumnRegridTransform` (one matrix for all
columns is its point; mixing the two makes both harder to read); cache
weights by coordinate revision (later optimization, not needed for
correctness).

**5. The vertical regrid parameter, on the consumer.**
`method` (`linear` | `conservative`), `coordinate` (`value` | `log`),
`extrapolation` (`undefined` | `nearest`). History sets it per collection
with `vertical_regrid:` next to `regrid:`; an ordinary import with
`vertical_regrid:` in its spec. It joins the import side of the
characteristic's signature, so imports asking for different parameters get
different chains. Defaults: `linear`; `log` for a linear regrid on a
`pressure` dimension, `value` otherwise; `undefined`. `log` with
`conservative` is incompatible at connect. An explicit key always wins.
A provider may record a method on its item (ExtData, Decision 9); as for
the horizontal regridder param, the provider's note is used when the
consumer declares none, and both declaring is incompatible.
*Alternatives:* defaults with parity to registry mode (`value`), which
leaves every History collection to opt in; inferring `conservative` from the
quantity type (hidden rule). The `log` default is a graph-only difference,
recorded in `scenario-parity.md`.

**6. Out of range is undefined by default.**
A linear target outside the source column (below the surface, above the
top) gets the undefined value; with `extrapolation: nearest`, the nearest
end value and one warning per weight build (today's behavior). An undefined
source value next to a target: the defined neighbor is used; both undefined
gives undefined (MAPL2 `regrid_eta_to_pressure`). Conservative: a
destination layer gets the overlap-weighted mean of the defined source
layers it overlaps; no defined overlap gives undefined. The fixed-to-fixed
step takes the same default; this changes graph behavior (its nearest test
is updated) and is recorded in `scenario-parity.md`.
*Alternatives:* keep nearest as the default (History differs from MAPL2);
two defaults by grid kind (harder to explain).

**7. Model-grid sameness.**
Two model grids are the same when they have the same id, or the same
declaring component, the same coordinate field name for the shared
dimension and the same level count. The common case is the first: one
component declares the grid and the others share the object through
`FROM_PARENT`. The second keeps two separately parsed declarations of one
grid from building a useless step. No step is built for the same grid; an
orientation difference still gets a flip. Graph only; registry mode keeps
`ModelVerticalGrid%matches`.
*Alternatives:* resolving both coordinates to NodeIds at match time (needs
the resolver inside `needs_extension_for`, which has none); same id only
(useless steps when a YAML redeclares the grid).

**8. The vertical delta-back operator remaps in cumulative weight.**
Same horizontal geometry only. Per column, the layer edges on each side are
the running sum of that side's weight from the top of the column (mT on the
Invoker side, mO on the owner side); the Invoker's edges are scaled so its
column total equals the owner's. The delta mass `mT (c - c0)` of each
Invoker layer is spread over the owner layers by overlap fraction of the
Invoker layer, then divided by mO and added to the owner. So the owner's
column total changes by exactly the Invoker's. Each side's top is found from
its resolved orientation. An undefined delta contributes nothing; an
undefined owner cell stays undefined. A column whose weight total is not
positive is an error naming the column. Without a weight, differing level
counts are an error. Same level count and same grid: the existing horizontal
operator applies. It is a stand-alone Transform here; the callback change
decides where it sits on the put path and reports a horizontal-and-vertical
pair as a named error until a combined operator exists.
*Alternatives:* remap in pressure with `PLE` bound on both sides
(Decision 3's mechanism; more inputs, and a layer mass that can disagree
with the contract's declared weight).

**9. ExtData hybrid-sigma files reuse the ordinary step.**
With `enable_vertical_regrid` and a hybrid-sigma file, ExtData declares a
model grid for the file's levels whose `pressure` field is an ExtData export
it computes from `ak`, `bk` and the file's surface pressure (time
interpolated like any other ExtData item). The rule may record a vertical
method on the export (Decision 5 provider note, default `conservative`).
The model's import then differs from the export in its vertical grid, and
the ordinary model-to-model step regrids. Without `enable_vertical_regrid`
ExtData keeps the basic grid, so registry runs that work today are
unchanged. Last task; only mass-mixing-ratio semantics.

**10. Where the pieces live.**
Requests, the resolver interface, both Transforms and the column kernels:
`graph/` (`graph/transforms/` for Transforms; kernels may use
`infrastructure/vertical/vertical/`, which is not legacy). The resolver
implementation and the component-name lookup: GraphBuilder. The parameter
parsing: `ComponentSpecParser` and History (they already parse `regrid:`).
`ModelVerticalGrid` gains the component name only.

## Risks / Trade-offs

- [The coordinate export is advertised in a component whose connect pass has
  not run, or its own characteristics are still DEFERRED.] → The resolver
  uses the hierarchy-wide forward network and the item's descriptor; a
  DEFERRED coordinate makes the step unsupported with the request named.
  Test with a sibling declared after the consumer.
- [The declaring component does not itself export the coordinate (a parent
  declares the grid, a child `DYN` exports `PLE`).] → The resolver looks in
  the declaring component's export ports, which include propagated child
  exports. If a GEOS layout still fails, the request names component and
  item.
- [Per-compute weight rebuild costs time on large grids.] → Measure on a
  C180 x 72 case before optimizing; caching by coordinate revision is local
  to the Transform.
- [The `log` and `undefined` defaults make graph output differ from registry
  output.] → Intended (MAPL2 behavior); recorded in `scenario-parity.md`
  and called out in the scenario expectations.
- [Scaling the Invoker's cumulative weight to the owner's total hides a real
  surface-pressure mismatch.] → The operator logs the largest relative
  scaling per compute when above a threshold; the callback change decides
  whether that is an error.

## Migration Plan

Graph mode only, behind `graph_mode`. No YAML change is required; the new
keys are optional and ignored in registry mode. The scenario table flips
`vertical_regridding_2` and `vertical_regridding_3` to ready. Rollback is
reverting the change; nothing outside graph mode depends on it.

## Open Questions

- The warning threshold for the cumulative-weight scaling in Decision 8.
- Whether History should also accept MAPL2's `vvars:` spelling as an alias
  of `vertical_regrid:` during migration (parsing only).
