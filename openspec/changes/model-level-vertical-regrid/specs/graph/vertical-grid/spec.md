## MODIFIED Requirements

### Requirement: Two vertical grids match when they declare the identical set of physical dimensions
When comparing a vertical-grid export against a vertical-grid import
that both reference a vertical-grid graph item, the two SHALL be
considered matching if and only if they reference the same item.
Otherwise, when both sides hold a vertical grid object, the two SHALL be
considered matching if and only if they are the same grid (same id), or
both are model grids declared by the same component that name the same
coordinate field for every physical dimension they share and have the
same number of levels, or the export grid reports that it matches the
import grid (the legacy vertical-grid `matches` rule; for example two
basic grids with the same number of levels match). When either side holds
no grid object, the two SHALL be considered matching if and only if they
carry the same grid id or, with no id, declare exactly the same set of
physical dimensions as coordinate-set members.

#### Scenario: Identical dimension sets match
- **WHEN** a vertical-grid export and a vertical-grid import that hold no
  grid object declare exactly the same set of physical dimensions
- **THEN** resolution reports them as matching

#### Scenario: Different dimension sets do not match
- **WHEN** a vertical-grid export and a vertical-grid import declare
  different sets of physical dimensions
- **THEN** resolution reports them as not matching, and proceeds to the
  dimension-adaptability check below rather than wiring them directly

#### Scenario: Two separately built grids that the legacy rule calls equal match
- **WHEN** a vertical-grid export and import hold two distinct basic grid
  objects (different ids) with the same number of levels
- **THEN** resolution reports them as matching and builds no
  vertical-grid step

#### Scenario: Two separately built fixed-level grids with identical levels do not match
- **WHEN** a vertical-grid export and import hold two distinct fixed-level
  grid objects (different ids) with the same physical dimension and
  identical levels
- **THEN** resolution reports them as not matching (a fixed-level grid
  matches another grid object only if that grid is a basic grid with the
  same level count) and builds a vertical column regrid step

#### Scenario: A model grid shared from the parent matches
- **WHEN** component `DYN` declares a 72-level model grid with
  `pressure: PLE`, its sibling `PHYS` takes the same grid from their
  parent, and `PHYS` imports `T` from `DYN`
- **THEN** resolution reports the two grids as matching and builds no
  vertical-grid step

#### Scenario: Two declarations of the same model grid by one component match
- **WHEN** an export and an import hold two distinct model grid objects
  (different ids) declared by the same component, both with 72 levels and
  both naming `PLE` for `pressure`
- **THEN** resolution reports them as matching and builds no vertical-grid
  step

#### Scenario: Model grids declared by different components do not match
- **WHEN** an export's model grid is declared by `DYN` and an import's
  model grid by `ExtData`, both naming a `pressure` field and both with 72
  levels
- **THEN** resolution reports them as not matching and builds a
  vertical-grid step

### Requirement: A vertical-grid mismatch delegates to extension-chain reporting rather than wiring directly
Once a mismatch's adaptation dimension has been identified (or the
mismatch has been reported as incompatible or ambiguous), resolution
SHALL delegate to the same extension-reuse chain-creation path used for
any other mismatched pair rather than wiring the export and import
directly or silently dropping the connection. For a field or vector item
with a single adaptation dimension, the vertical-grid step SHALL be a
column regrid that also reverses the level order when the two
orientations differ; for a vector it regrids every member with the same
weights. When both grids carry level values for that dimension the
weights SHALL be static. When either grid is a model grid, the step SHALL
read that grid's coordinate field for the dimension as an auxiliary input
(capability `graph/chain-auxiliary-inputs`), and its weights SHALL follow
the coordinate's current values. Two basic grids with different level
counts SHALL be reported incompatible. A side with no grid object, a
model grid whose coordinate cannot be resolved, an item that is neither a
field nor a vector (a bracket is a field by this step; a plain field
bundle and a vector-bracket are not), or a non-center vertical stagger
SHALL be reported as an explicit unsupported vertical-grid step at
connect time.

#### Scenario: A resolvable single-dimension mismatch between fixed-level grids builds a column regrid
- **WHEN** a mismatched field export and import have fixed-level vertical
  grids that share exactly one physical dimension
- **THEN** resolution builds a vertical column regrid step, and that step
  also covers any vertical orientation mismatch between the two items

#### Scenario: A vector with a single-dimension mismatch builds a bundle column regrid
- **WHEN** a mismatched vector export and import have fixed-level
  vertical grids that share exactly one physical dimension
- **THEN** resolution builds one vertical column regrid step on the
  bundle; the output members are created at compute with the import's
  level count, vertical grid, stagger and alignment

#### Scenario: A plain field bundle with a vertical-grid mismatch is unsupported
- **WHEN** a mismatched plain field-bundle or vector-bracket export and
  import have fixed-level vertical grids that share one physical dimension
- **THEN** resolution reports the vertical-grid step unsupported and
  builds no step

#### Scenario: A resolvable single-dimension mismatch still fails explicitly when no provider exists
- **WHEN** a mismatched vertical-grid export and import identify exactly
  one adaptation dimension, and at least one side has no grid object
- **THEN** resolution reports an explicit, diagnosable unsupported
  vertical-grid step rather than wiring the connection directly

#### Scenario: A model grid to fixed levels builds a regrid that reads the coordinate
- **WHEN** a field export `T` is on a model grid declared by `DYN` with
  `pressure: PLE`, and its import is on a fixed-levels `pressure` grid
  `[1000, 850, 500]` hPa
- **THEN** resolution builds one vertical-grid step whose auxiliary input
  is `DYN`'s `PLE`, adapted to the import's horizontal geometry and to
  hPa, and the scenarios `vertical_regridding_2` and
  `vertical_regridding_3` connect without a pending step

#### Scenario: Model grid to model grid reads both coordinates
- **WHEN** a field export is on a model grid declared by `ExtData` and its
  import on a model grid declared by `DYN`, both with a `pressure` field
- **THEN** the vertical-grid step has two auxiliary inputs, the export
  side's coordinate adapted to the import's horizontal geometry and units,
  and the import side's coordinate

#### Scenario: A changed coordinate changes the result
- **WHEN** `DYN` updates `PLE` between two pulls of the import and `T` is
  unchanged
- **THEN** the second pull recomputes the vertical step from the new `PLE`

#### Scenario: A model grid whose coordinate cannot be resolved is unsupported
- **WHEN** a model grid names `pressure: PLE` but its declaring component
  has no export `PLE`
- **THEN** resolution reports the vertical-grid step unsupported, naming
  the component and `PLE`, and builds no step

#### Scenario: A non-center stagger across a vertical-grid mismatch fails at connect time
- **WHEN** a field export and import differ in vertical grid and the
  item's vertical stagger is not center
- **THEN** resolution reports the vertical-grid step unsupported at
  connect time

## ADDED Requirements

### Requirement: The consumer chooses the vertical method, coordinate function and out-of-range treatment
An import, and a History collection for all its imports, SHALL be able to
declare a vertical regrid parameter with `method` (`linear` or
`conservative`), `coordinate` (`value` or `log`) and `extrapolation`
(`undefined` or `nearest`). An undeclared `method` SHALL be `linear`; an
undeclared `coordinate` SHALL be `log` for a linear regrid on a
`pressure` dimension and `value` otherwise; an undeclared `extrapolation`
SHALL be `undefined`. A declared value SHALL always win over a default.
Imports that declare different parameters SHALL NOT share a vertical
step. `conservative` with `log` SHALL be reported incompatible at
connect. When the consumer declares no method and the provider recorded
one on its item, the provider's method SHALL be used; when both declare
one, the pair SHALL be reported incompatible. Registry mode SHALL ignore
the parameter.

#### Scenario: History on pressure levels defaults to linear in log p
- **WHEN** a History collection on fixed `pressure` levels declares no
  `vertical_regrid:`, and `T` is on a model grid
- **THEN** each target level's value is interpolated linearly in the log
  of pressure between the two bracketing source levels

#### Scenario: An explicit coordinate wins
- **WHEN** the same collection declares `vertical_regrid: {coordinate: value}`
- **THEN** the interpolation is linear in pressure

#### Scenario: Two collections with different parameters
- **WHEN** one collection declares `coordinate: log` and another
  `coordinate: value` for the same export on the same grids
- **THEN** each gets its own vertical step

#### Scenario: Conservative in log p is refused
- **WHEN** an import declares `vertical_regrid: {method: conservative, coordinate: log}`
- **THEN** the pair is reported incompatible at connect, naming the
  vertical regrid parameter

### Requirement: A target outside the source column is undefined unless the consumer asks for nearest
For a linear vertical step, a target level outside the range of the
source column SHALL get the undefined value, unless the consumer declared
`extrapolation: nearest`, in which case it SHALL get the nearest end value
and one warning SHALL be logged per weight build. When one of the two
source values bracketing a target is undefined, the target SHALL take the
other; when both are undefined, the target SHALL be undefined. This SHALL
hold for static and for live-coordinate steps.

#### Scenario: Below the surface
- **WHEN** a column's surface pressure is 600 hPa and History asks for
  `T` at 850 and 1000 hPa
- **THEN** both targets are undefined in that column, and defined in
  columns whose surface pressure exceeds 1000 hPa

#### Scenario: Nearest on request
- **WHEN** the same collection declares `extrapolation: nearest`
- **THEN** both targets take the value of the lowest source level, and one
  warning is logged

#### Scenario: Fixed levels out of range
- **WHEN** a fixed-levels export on `[1000, 850, 700]` hPa feeds an import
  on `[1050, 800]` hPa with no parameter declared
- **THEN** the target at 1050 hPa is undefined and the target at 800 hPa
  is interpolated

### Requirement: The conservative method preserves each column's integral over the overlap
For `method: conservative` both grids SHALL provide layer edges for the
shared dimension (a model grid's coordinate at edges); otherwise the step
SHALL be reported unsupported at connect. Each destination layer SHALL be
the mean of the defined source values weighted by the coordinate length
of their overlap with that layer. A destination layer with no defined
overlap SHALL be undefined. Where the destination column lies within the
source column, the column integral of the value over the coordinate SHALL
be preserved within round-off.

#### Scenario: Column integral is preserved
- **WHEN** a mixing ratio on a 72-level model grid is regridded
  conservatively to a 47-level model grid whose column lies within the
  source column
- **THEN** in every column the sum over layers of value times pressure
  thickness agrees between source and destination within round-off

#### Scenario: A partly covered layer
- **WHEN** a destination layer extends above the source model top
- **THEN** it holds the mean over the part that overlaps the source
  column, and a destination layer entirely above the top is undefined

#### Scenario: Conservative onto fixed levels is unsupported
- **WHEN** an import on a fixed-levels grid declares `method: conservative`
  against a model-grid export
- **THEN** the step is reported unsupported at connect, naming the missing
  layer edges
