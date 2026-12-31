## ADDED Requirements

### Requirement: ExtData describes a hybrid-sigma file as a model grid with a computed pressure field
When a rule enables vertical regridding and its file is on hybrid-sigma
levels (`ak`, `bk` and a surface pressure in the file), ExtData SHALL
describe the item's levels as a model grid it declares, whose `pressure`
field is an ExtData export holding the file's layer-edge pressures,
computed as `ak + bk * PS` from the surface pressure at the same time as
the item. The rule SHALL be able to record a vertical method on the
item, `conservative` by default. A consumer on another vertical grid SHALL
then receive the item through the ordinary vertical-grid step. When the
rule does not enable vertical regridding, ExtData SHALL describe the item
as today.

#### Scenario: 47-level file to the 72-level model
- **WHEN** a rule with `enable_vertical_regrid: true` reads a 47-level
  hybrid-sigma file for `O3` and the model imports `O3` on its 72-level
  model grid
- **THEN** the model receives `O3` regridded conservatively from the file's
  computed edge pressures to `DYN`'s `PLE`, and the column integral over
  pressure is preserved where the model column lies within the file
  column

#### Scenario: The pressure field follows the file's surface pressure
- **WHEN** the file's surface pressure differs between two times
- **THEN** the computed edge pressures, and the regridded `O3`, follow the
  surface pressure interpolated to the current time

#### Scenario: Rule without vertical regridding
- **WHEN** the rule does not enable vertical regridding
- **THEN** the item is described by its level count only, as before

#### Scenario: Consumer also declares a method
- **WHEN** the rule records `conservative` and the importing component
  declares `vertical_regrid: {method: linear}`
- **THEN** the pair is reported incompatible at connect, naming the
  vertical method
