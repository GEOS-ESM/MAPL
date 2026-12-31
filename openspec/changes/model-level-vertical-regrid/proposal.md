## Why

In graph mode a vertical regrid works only between two fixed-levels grids.
A model grid, whose levels are a field such as `PLE` that changes every
step, is reported unsupported at connect. So a History collection on
pressure levels, a component on another model grid, and an ExtData file on
hybrid-sigma levels cannot be fed by the graph, although registry mode
already regrids from a model grid (linearly, in raw pressure). The graph
has no conservative vertical remap at all, so a callback whose Invoker works
on other levels (#5653, slice 3) has no way to return its change to the
owner. Issues #5425 (log-p interpolation, undefined values below ground) and
#5430 (the conservative map's strict domain) describe what the regrid must
do once it exists.

## What Changes

- **Auxiliary inputs for chain steps.** A characteristic's chain step may
  ask for extra inputs besides the item it transforms (for example the
  coordinate field of a grid). Each request is generic: an item of a named
  component, adapted to stated characteristics. GraphBuilder resolves it to
  a graph item, building a private extension chain when the item must be
  adapted. The edges are ordinary forward-network edges. GraphBuilder stays
  characteristic-agnostic.
- **Model-grid vertical regrid.** A vertical-grid mismatch where one or both
  sides is a model grid becomes a real step whose weights are rebuilt from
  the live coordinate field each time that field changes. The source's
  coordinate is adapted to the consumer's horizontal geometry and units.
- **A vertical regrid parameter on the consumer.** An import, and a History
  collection through a new `vertical_regrid:` key, may choose the method
  (`linear` or `conservative`), the interpolation coordinate (`value` or
  `log`) and the out-of-range treatment (`undefined` or `nearest`). The
  defaults are `linear`, `log` for a pressure dimension (`value`
  otherwise), and `undefined`. An explicit key always wins.
- **Out-of-range values are undefined by default.** A target outside the
  source column gets the undefined value instead of the nearest end value.
  The conservative method fills only the part of a layer that overlaps the
  source column.
- **Model-grid sameness.** Two model grids are the same when their shared
  dimension's coordinate resolves to the same graph item and the level
  counts agree; then no step is built.
- **Conservative vertical delta-back operator.** A stand-alone Transform
  that returns a weighted change to the owner across vertical grids on one
  horizontal grid, remapping in cumulative weight (air mass). It is
  specified and tested here; wiring it into callbacks stays with the
  callback change.
- **ExtData hybrid-sigma files.** ExtData describes such a file's levels as
  a model grid with a pressure-edge field it computes from the file's `ak`,
  `bk` and surface pressure, so the ordinary conservative model-to-model
  step delivers the data on the model's levels.
- **BREAKING (graph mode only):** the fixed-to-fixed linear step changes its
  out-of-range default from nearest to undefined. Registry mode is
  unchanged.

## Capabilities

### New Capabilities
- `graph/chain-auxiliary-inputs`: a chain step's requests for extra inputs,
  how they are resolved, wired, reported and frozen.
- `graph/vertical-delta-back`: the conservative vertical delta-back operator
  for weighted callback arguments on one horizontal grid.
- `extdata/hybrid-sigma-vertical-grid`: ExtData's description of a
  hybrid-sigma file as a model grid with a computed pressure field.

### Modified Capabilities
- `graph/vertical-grid`: model grids become regriddable; model-grid
  sameness; the consumer's vertical regrid parameter; out-of-range
  treatment; the conservative method.

## Impact

- Graph core: `ExtensionResolution` (requests and binding),
  `VerticalGridCharacteristic`, a new model-grid regrid Transform beside
  `VerticalColumnRegridTransform`, a new vertical delta-back Transform; the
  vertical maps in `infrastructure/vertical/vertical/` are reused or
  duplicated as needed.
- GraphBuilder: a resolver for auxiliary-input requests; a record of which
  component declared each vertical grid.
- Specs and parsing: the `vertical_regrid:` key for History collections and
  for imports.
- ExtData: `PrimaryExport` (model grid and computed pressure field for
  hybrid-sigma files).
- Scenarios `vertical_regridding_2` and `vertical_regridding_3` move from
  pending to ready. `docs/graph/scenario-parity.md` gains rows for the log-p
  default, the undefined default, and model-grid sameness.
- Registry mode and GEOS YAML are unchanged; the new keys are optional.
