## ADDED Requirements

### Requirement: A chain step may require auxiliary inputs
A transform step that a characteristic builds for an extension chain
SHALL be able to require named auxiliary inputs besides the item it
transforms. Each requirement SHALL name only a port, a component, an item
short name, and the characteristics the bound item must have; it SHALL
NOT name a characteristic kind. A step that requires no auxiliary input
SHALL be built and wired exactly as before.

#### Scenario: A step with one auxiliary input
- **WHEN** a vertical-grid step requires port `source_coordinate` bound to
  component `DYN`'s item `PLE` on the import's geometry in hPa
- **THEN** the built step has three bound inputs and outputs:
  `source_field`, `destination_field` and `source_coordinate`, and the
  forward network has an edge from the bound item to the step

#### Scenario: A step with none
- **WHEN** a units step requires no auxiliary input
- **THEN** it has exactly the two ports and edges it has today

### Requirement: An auxiliary input is resolved to the named item, adapted when needed
The framework SHALL resolve each required auxiliary input to the named
component's export of that name. When that export already has the
required characteristics, the step's port SHALL be bound to it. Otherwise
the framework SHALL bind the port to the end of an extension chain from
that export to the required characteristics, built and reused by the same
rules as any other extension chain.

#### Scenario: Adapted coordinate
- **WHEN** `DYN`'s `PLE` is on C180 in Pa and the step requires it on the
  1-degree History geometry in hPa
- **THEN** the port is bound to a framework item produced by a horizontal
  step and a units step from `PLE`

#### Scenario: Two consumers share the adapted coordinate
- **WHEN** two History collections on the same 1-degree geometry each get
  a vertical step that requires `DYN`'s `PLE` in hPa
- **THEN** both ports are bound to the same adapted item, and `PLE` is
  regridded once per update

#### Scenario: No adaptation needed
- **WHEN** the required characteristics are those `PLE` already has
- **THEN** the port is bound to `PLE` itself

### Requirement: An auxiliary input that cannot be resolved makes the step unsupported
When the named component has no export of that name, the export cannot be
adapted to the required characteristics, or the export's own
characteristics are unresolved, the step SHALL be reported unsupported
with a message naming the port, the component and the item, and the pair
SHALL end as any other pair that cannot connect. Resolution SHALL NOT
raise.

#### Scenario: Missing coordinate export
- **WHEN** a step requires `DYN`'s `PLE` and `DYN` has no export `PLE`
- **THEN** the pair is reported unsupported with a message naming
  `source_coordinate`, `DYN` and `PLE`, and no partial step remains in the
  graph

### Requirement: Auxiliary inputs are ordinary demand-driven dependencies
An auxiliary input's edge SHALL be part of the hierarchy's forward
network. Pulling the step's output SHALL bring every auxiliary input up to
date first, and a change in an auxiliary input alone SHALL make the step
run again. Freeze SHALL fail for a step whose required auxiliary port is
unbound, and the visualization SHALL show the auxiliary edges.

#### Scenario: Only the auxiliary input changed
- **WHEN** `PLE` advances its revision and the transformed item does not
- **THEN** the next pull of the import runs the vertical step again

#### Scenario: Unbound auxiliary port at freeze
- **WHEN** a step declares a required auxiliary port that nothing bound
- **THEN** freeze fails, naming the step and the port
