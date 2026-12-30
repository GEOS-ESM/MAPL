# Adding or converting a characteristic

How to give a state-item description axis its target form: a
`StateItemCharacteristic` with generic status, an Info write method, and
a `VariableSpec` factory. PhysicalUnits (`B3-Units`) is the worked
example; TypeKind (`B3-TypeKind`) is the worked example for a
structural kind with a MIRRORED sentinel; UngriddedDims
(`B3-UngriddedDims`) adds a kind with its own shape set and a
descriptor-side duplicate removed; StandardName (`B3-StandardName`) is the
worked example for deleting a subclass's own status check; Attributes
(`B3-Attributes`) is the worked example for a kind with no Info key; LongName
(`B3-LongName`) is the worked example for a never-compared kind with a
default chain; RestartMode (`B3-RestartMode`) is the worked example for a
per-alias kind written by `populate_one`; QuantityType, Conservation and
Normalization (`B3-QuantityType`, `B3-Conservation`, `B3-Normalization`) are
the worked example for three kinds that share one shape set and one
metadata-valued Info key each. Later B3 tasks refine this file.

Design authority: `openspec/changes/archive/2026-11-11-characteristic-separation-of-concerns/design.md`
(removed from the tree; read with `git show
graph-phase-5-archive:openspec/changes/archive/2026-11-11-characteristic-separation-of-concerns/design.md`)
(§2 status, §3 Info facade, §4.3 applicability, §5 factories). Rules:
`docs/graph/CONVENTIONS.md`.

## Checklist

1. **Characteristic type** (`graph/characteristics/<Name>Characteristic.F90`)
   - Extends `ValueCharacteristic` (value held inline) or
     `ReferenceCharacteristic` (holds a `NodeId`).
   - Implements the deferred `get_kind`, `needs_extension_for`,
     `build_transform`, `get_signature`. A `build_transform` with no
     Transform for a pair sets `outcome = BUILD_TRANSFORM_UNSUPPORTED`
     (`rc` stays `_SUCCESS`; `transformer` stays unallocated). A pair that
     can never connect sets `outcome = BUILD_TRANSFORM_INCOMPATIBLE` (also
     `_SUCCESS`; reported as a connection conflict). A built Transform sets
     `outcome = BUILD_TRANSFORM_OK`. The outcome type is
     `BuildTransformOutcome` (`BuildTransformOutcome.F90`). The test for
     the second: legacy rejects every mismatch of two non-mirror values and
     no reachable case converts data (see CONVENTIONS.md; StandardName and
     QuantityType's basis-only mismatch fail the test and stay unsupported).
     Use `_FAIL` only for genuine errors.
   - **No status logic in the subclass.** `needs_extension_for` compares
     values only; `StateItemDescriptor%resolve_pair` decides from the
     two statuses and calls it only when both sides are SPECIFIED.
     A value wildcard is not status: a rule such as "an unknown quantity
     type matches anything" or "`BASIS_NONE` matches any basis" is part of
     the value comparison. Both sides stay SPECIFIED. For a kind that has
     such a value wildcard, an undeclared value is SPECIFIED with the
     wildcard value, not UNCHECKED (QuantityType). Kinds whose undeclared
     value means "unknown" without a wildcard value (PhysicalUnits,
     StandardName, LongName) use UNCHECKED.
   - Must tolerate a valueless instance (UNCHECKED, MIRRORED, DEFERRED):
     accessors and `get_signature` must not touch an unallocated
     component. `PhysicalUnitsCharacteristic%get_units` returns `''`.
2. **Status at construction**
   - The value constructor (`<Name>Characteristic(value)`) sets
     SPECIFIED. It does not interpret `VariableSpec` sentinels (such as
     `MAPL_TYPEKIND_MIRROR`); the factory does, and sets MIRRORED itself.
   - A default-initialized variable (`type(<Name>Characteristic) :: c`)
     is INVALID. INVALID fails `resolve_pair` at connect time and fails
     the freeze check (`StateItemDescriptor%check_resolved`).
   - Therefore a factory must either call the value constructor or set
     the status explicitly (`call c%set_status(CHARACTERISTIC_STATUS_UNCHECKED)`,
     MIRRORED, DEFERRED). Never insert a default-initialized
     characteristic.
3. **Info write** (`write_info`, `is_structural`)
   - Override `write_info(this, handle, phase, rc)`. The base version
     `_FAIL`s naming the kind, so `sync_to_info` on a descriptor holding
     an unconverted kind fails loudly. A kind with no Info key (design
     §3.4: Attributes, Expression) still overrides it, as a successful
     no-op, so that `sync_to_info` does not fail on it.
   - Inspect `handle%itemType()` and call `MAPL_FieldSet` /
     `MAPL_FieldBundleSet` / `MAPL_StateSet` once with only this
     characteristic's own keywords (design.md §3.4 table). Fail for a
     handle kind the characteristic does not apply to.
   - `sync_to_info` calls `write_info` only for SPECIFIED and UNCHECKED
     entries. Decide what UNCHECKED writes (§3.3: `'<unknown>'` for units
     and standard_name, nothing for every other key). MIRRORED and
     DEFERRED never reach `write_info`; do not invent a marker for them.
   - Phases (`SYNC_PHASE_STRUCTURAL`, `SYNC_PHASE_DESCRIPTIVE`,
     `SYNC_PHASE_ADVERTISED`, in `mapl_StateItemCharacteristic_mod`):
     STRUCTURAL runs between empty-create and complete; DESCRIPTIVE may
     run on a completed field; ADVERTISED runs on a Field that is only
     created, when the graph fills a user state at advertise (non-structural
     keys only). Override `is_structural()` to return `.true.` for creation
     inputs (Geometry, VerticalGrid, VerticalStagger, TypeKind,
     UngriddedDims); `sync_to_info` skips them in DESCRIPTIVE and
     ADVERTISED. A descriptive kind needs no phase test: it is written in
     all three (StandardName, LongName, RestartMode).
   - Override `is_per_alias()` to return `.true.` only for a key that
     `MAPL_FieldSet` stores under the item's own `MAPL_NamedAlias` id
     (`restart_mode`, a Field's `long_name`). `populate_one` writes just
     those through `StateItemDescriptor%sync_per_alias_to_info`; the
     field-wide keys belong to the exporting item and must not be
     rewritten through an import's alias.
   - A descriptive characteristic whose keyword is a `FieldSet`
     FieldDelta trigger (`geom`, `vgrid`, `typekind`, `num_levels`,
     `units`) must also return early unless the phase is STRUCTURAL.
     PhysicalUnits does this, except that it also writes `units` in
     ADVERTISED, where the Field is only created and the write is safe
     (`PhysicalUnitsCharacteristic.F90:130-133`).
4. **Factory** (`specs/VariableSpec/make_characteristics.F90`, a submodule
   of `mapl_VariableSpec_mod`)
   - Add a private `subroutine make_<name>_characteristic(spec, descriptor, rc)`
     to the submodule, and register it in the `factories` array in
     `make_characteristics` (size the array and add one
     `factories(n)%make => ...` line). `VariableSpec.F90` is not edited:
     only `make_characteristics` is type-bound.
   - Apply §4.3 applicability first, as an allowlist: insert only for the
     shapes the table lists for this kind and return for everything else.
     Kinds that apply to every field-carrying shape (FIELD, BRACKET,
     VECTOR, VECTORBRACKET, FIELDBUNDLE, EXPRESSION) call the submodule's
     `carries_field_description(spec%itemType)`; a kind with a different
     set writes its own list. A denylist silently covers `MAPL_STATEITEM_UNKNOWN`, the service
     provider/subscriber flags, and any shape added later.
   - Apply the §5 status rule. Values the component supplies later are
     DEFERRED, not MIRRORED. MIRRORED comes only from an explicit mirror
     sentinel. List any legacy "absent means mirror" cases you find in
     the commit message.
5. **Wire it in**: add the factory to the list in
   `specs/VariableSpec/make_characteristics.F90` (advertise calls
   `var_spec%make_characteristics(descriptor, _RC)`, which runs every
   registered factory). `GraphBuilder_Advertising_smod.F90` needs no
   change and must not name the kind or the concrete type.
   Materialization needs no kind-specific code: it syncs the node's
   descriptor to Info (see "Extension chains and materialization").
6. **Tests**
   - `graph/tests/Test_StateItemDescriptor.pf`: `sync_to_info` writes the
     SPECIFIED and UNCHECKED values in the right phases and skips the
     others, on both a Field and a FieldBundle handle. An empty field
     has no Info for a creation-input key, so a "not written" test seeds
     the key first and checks it is unchanged.
   - `tests/Test_VariableSpecCharacteristics.pf`: factory status and
     value per input, every applicable shape, and no entry for
     non-applicable shapes (including `MAPL_STATEITEM_UNKNOWN` and the
     service provider/subscriber flags).
   - Existing `Test_StatusResolution.pf` covers the status table; add a
     case only if the kind changes it.

## PhysicalUnits as implemented

| Input (`VariableSpec%units`) | Shape | Entry |
|---|---|---|
| allocated, not `'<unknown>'` | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE, EXPRESSION | SPECIFIED with the value |
| unallocated or `'<unknown>'` | same | UNCHECKED, no value |
| any | every other flag (STATE, SERVICE, WILDCARD, UNKNOWN, ...) | none |

- UNCHECKED on either side matches (no conversion), which equals the
  old behavior of omitting the entry.
- `write_info` writes `units=` only in STRUCTURAL and ADVERTISED; UNCHECKED writes
  `'<unknown>'` (`UNKNOWN_UNITS`). Legacy's `'/$MIRROR$'` marker is not
  reproduced (owner Q11): units are never MIRRORED.
- Materialization writes units through `write_info` only; an UNCHECKED
  import yields `'<unknown>'`.

## TypeKind as implemented

| Input (`VariableSpec%typekind`) | Shape | Entry |
|---|---|---|
| `DEFERRED_TYPEKIND` (explicit marker, plain exports and internals) | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE | DEFERRED, no value |
| `MAPL_TYPEKIND_MIRROR` | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE, EXPRESSION | MIRRORED, no value |
| any other flag, including the R4 default | same | SPECIFIED with the label (`'R4'`, `'R8'`, `'I4'`, `'I8'`, `'LOGICAL'`) |
| any | every other flag | none |

- DEFERRED only with the explicit marker (`DEFERRED_TYPEKIND` in `deferred=` on
  `make_VariableSpec` and `MAPL_GridCompAddSpec`; no YAML key): the
  component that owns the item records the typekind in its own phase and
  `TypeKindCharacteristic%harvest` reads it back. Otherwise
  `VariableSpec%typekind` has a concrete default (design §5, owner A12), and
  the marker cannot tell a declared R4 from that default, so it conflicts
  only with a mirror request.
- Legacy absent-means-mirror: `TypekindAspect()` with no argument is
  MIRRORED, but `make_TypekindAspect` always passes `this%typekind`
  (default R4), so no `VariableSpec` reaches it. None reproduced.
- `is_structural()` is `.true.`; `write_info` writes `typekind=` through
  `MAPL_FieldSet`/`MAPL_FieldBundleSet`. MIRRORED never reaches it
  (`sync_to_info` filters), and UNCHECKED is not a TypeKind state.

## UngriddedDims as implemented

| Input (`VariableSpec%ungridded_dims`) | Shape | Entry |
|---|---|---|
| `DEFERRED_UNGRIDDED_DIMS` (explicit marker, plain exports and internals) | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE | DELEGATED, no value |
| `is_mirror()` | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE, EXPRESSION | MIRRORED, no value |
| anything else, including the empty default | same | SPECIFIED with the dims |
| any | every other flag (STATE, SERVICE, WILDCARD, ...) | none |

- Own shape set: design §4.3 lists no UNGRIDDED_DIMS for STATE, SERVICE
  or WILDCARD, so the factory uses `has_field_metadata`, not every shape.
  Before this task the kind was inserted for every shape; the only
  difference is the missing entries on those shapes. B3-Expression
  (task 3.12) widened `has_field_metadata` to include EXPRESSION, closing
  a gap where an EXPRESSION export had no UNGRIDDED_DIMS entry and so
  silently matched an import that declared ungridded dims.
- DELEGATED only with the explicit marker (`ungridded_dims: deferred` in
  YAML, `DEFERRED_UNGRIDDED_DIMS` in `deferred=` on `make_VariableSpec`
  and `MAPL_GridCompAddSpec`); otherwise the value is as declared (empty by
  default, and an empty declaration is a concrete "none").
- Adding a new deferred marker takes a `DEFERRED_*` kind (and updated
  `NUM_DEFERRED_KINDS`) in `specs/DeferredCharacteristics.F90`, the kind's
  diagnostic key and "holds a concrete value" test in `deferred_key` and
  `holds_concrete_value` of `specs/VariableSpec.F90`, a
  `spec%deferred%is_deferred(...)` check in its `make_*_characteristic`, an
  export from `API.F90` for callers that `use MAPL`, and a `deferred%mark(...)`
  mapping in `parse_var_specs.F90` when the marker has a YAML key.
- Legacy absent-means-mirror: `UngriddedDimsAspect()` with no argument is
  mirror, but `make_UngriddedDimsAspect` always passes
  `this%ungridded_dims` (non-mirror default), so only an explicit
  `UngriddedDims(is_mirror=.true.)` reaches it. No "absent means mirror"
  default is reproduced. The other legacy path, `update_from_payload`
  (reads the dims back from the realized Field or bundle), is reproduced
  only in part: see the read-back bullet below.
- The value constructor stores whatever it is given; the factory turns a
  mirror `UngriddedDims` into MIRRORED status, so a MIRRORED instance
  holds an empty `UngriddedDims` and never carries `is_mirror`.
- `is_structural()` is `.true.`; `write_info` writes `ungridded_dims=`
  through `MAPL_FieldSet`/`MAPL_FieldBundleSet`. MIRRORED never reaches it.
- Read-back (a provider that learns the dims at realize time, ExtData for a
  file variable with an extra dimension, records them on its export):
  `harvest` reads the dims from the realized Field or bundle Info into
  `CharacteristicDefaults`; `wants_harvest` is true for a DEFERRED and for a
  SPECIFIED entry (the second so a conflict can be checked), so the harvest
  visits every such node. A DEFERRED entry takes the recorded dims,
  including recorded-empty dims (a 2-D file), and becomes SPECIFIED. A
  SPECIFIED entry whose value differs from the recorded one keeps its value
  and latches a conflict, `resolution_conflict(item_name)`. "Differs" is the
  full `UngriddedDims /=`: the mirror flag, the number and order of
  dimensions, and for each dimension its type, name, units, extent and
  coordinates. The message prints `name:extent(units)` per dimension and,
  when those forms are equal, says that the dimension type or the
  coordinates differ. `descriptor%check_conflicts` raises it at freeze for
  every node, consumed or not (connect only logs the failure of the
  harvest), naming the item and both values and pointing at the marker.
  Nothing recorded (the read-back is a mirror) never fills and never
  conflicts; MIRRORED entries take nothing. A DEFERRED entry nobody fills
  fails freeze like any other DEFERRED kind, but that check covers only
  exports that something consumes. The item's structural write after the
  connect-time harvest keeps what was recorded: the harvest runs in the
  connect hook, before the full state population writes the descriptor onto
  the created item.
- `StateItemDescriptor` no longer has an `ungridded_dims` component or
  `get/set_ungridded_dims`. Materialization writes the value through
  `write_info`.

## Geometry as implemented

First kind with a DEFERRED value (a value the component supplies later).

| Input | Shape | Entry |
|---|---|---|
| `VariableSpec%geom` (with or without `geom_id`) or `geom_id` alone | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE, EXPRESSION | SPECIFIED |
| `VariableSpec%mirror_geom` and no geom | same | MIRRORED |
| nothing declared | same, except EXPRESSION | DEFERRED |
| nothing declared | EXPRESSION | MIRRORED (the §2.4 allowlist case) |
| any | STATE, WILDCARD, SERVICE, other flags | none (SERVICE: its members are checked against the provider component's geom) |

- A mirror is rejected by the generic rule (A21): it is allowed only on an
  IMPORT, or on an EXPRESSION export; an INTERNAL or any other export never
  has one. An EXPRESSION is allowed only as an export. The rule is one
  helper, `intent_rule_violation`, called by `make_VariableSpec` and by the
  check after the factory loop in `make_characteristics`. The same helper
  also holds the shape x intent rules: a BRACKET or VECTORBRACKET is never
  an IMPORT (INTERNAL is allowed) and a WILDCARD is only an IMPORT. A
  characteristic that adds a mirror value adds it to
  `VariableSpec%requests_mirror()`.
- A DEFERRED entry is filled by `StateItemDescriptor%resolve_deferred`,
  which offers a `CharacteristicDefaults` (the values a component
  supplies, for example geom, vertical grid, stagger, quantity type) to every
  DEFERRED characteristic. `StateItemCharacteristic`'s
  default `resolve_deferred` does nothing; a new kind with a
  component-supplied value overrides it and adds its field to
  `CharacteristicDefaults`. GEOM_B (`graphbuilder_resolve_deferred`) is the
  first caller.
- An item with no declared geom and a component with no default geom stays
  DEFERRED. It is not papered over with UNCHECKED or MIRRORED. The
  component fills it in its own init phase by setting the geom on the
  item's field or bundle (`MAPL_FieldSet(geom=)`); `graphbuilder_harvest_deferred`
  reads that back at the start of connection resolution (exports and
  internals only; imports get geometry from the connected export). Statistics
  does this in `INIT_REALIZE_PROVIDED`.
- A connection with a DEFERRED side waits (`PAIR_WAIT`) and is retried on
  a later pass. A characteristic still DEFERRED at freeze is reported.
- No import is turned MIRRORED implicitly: absent geom is DEFERRED and
  waits like any other DEFERRED item. This differs from the legacy aspect,
  where an absent geom meant MIRRORED. A component whose imports should
  adopt the connected export's geometry says so: `mirror_geom=.true.` on
  `MAPL_GridCompAddSpec`, or `geometry_mirror: true` on a YAML variable.
  Statistics imports and History collection imports (when the collection
  declares no `geom:`) do this.
- Only the geometry identity and `horizontal_dims_spec` are compared; the
  `ESMF_Geom` and regridder param are carried for `write_info`.
- `is_structural()` is `.true.`; `write_info` writes `geom=`,
  `horizontal_dims_spec=` and `regridder_param_info=` through
  `MAPL_FieldSet` / `MAPL_FieldBundleSet`. DEFERRED and MIRRORED never
  reach it.
- `StateItemDescriptor` no longer has `declared_geom` or
  `get/set_declared_geom`; materialization takes the geom only from the
  node's GEOMETRY characteristic (no owner fallback).
- `build_transform`: when both sides hold an `ESMF_Geom`, a
  `HorizontalRegridTransform` (a `HorizontalBundleRegridTransform` through
  `build_transform_for_item` for a VECTOR or BRACKET tip) with the param from `select_regridder_param`
  (the side that declares one, else the default). An id-only pair (the
  component-level geometry wiring) reports unsupported. Both sides declaring
  a regridder param reports incompatible. `get_signature` includes the param,
  so imports asking for different methods do not share a chain. A held geom
  with no `geom_id` is named in the signature by its MAPL geom id.
  `build_transform_for_item` dispatches on the tip's ITEM_SHAPE item class:
  FIELD gets `HorizontalRegridTransform`; VECTOR and BRACKET get
  `HorizontalBundleRegridTransform`; FIELDBUNDLE, VECTORBRACKET, SERVICE,
  STATE and WILDCARD report unsupported. A tip with no ITEM_SHAPE entry is
  not restricted. A chain link takes its declared item class from its
  ITEM_SHAPE entry (`StateItemDescriptor%take_declared_item_type_from_shape`;
  an EXPRESSION shape gives FIELD). `materialize_extension_chain` materializes
  a VECTOR or BRACKET link as an allocated bundle with no members (the
  Transform creates the members at compute) and refuses any other non-FIELD
  link with `unsupported_item_class:<class>`. An export the graph creates as a
  VECTOR or BRACKET bundle (not a chain link) gets its members at connect.

## VerticalGrid as implemented

Second kind with a DEFERRED value; it reuses Geometry's machinery.

| Input | Shape | Entry |
|---|---|---|
| `vertical_stagger` NONE | any | none (no vertical dimension) |
| `VariableSpec%vertical_grid` | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE | SPECIFIED, holding the `VerticalGrid` |
| `VariableSpec%mirror_vgrid` and no grid | same | MIRRORED |
| nothing declared | same | DEFERRED |
| nothing declared | EXPRESSION | MIRRORED (the §2.4 allowlist case) |
| `VERTICALGRID` composite | STATE | SPECIFIED, dimension names only |
| any | SERVICE, other STATE, WILDCARD | none |

- `CharacteristicDefaults` also carries the component's vertical grid;
  `graphbuilder_resolve_deferred` (GEOM_B) sets it from
  `OuterMetaComponent%get_vertical_grid`.
- A kind that does not apply when the component supplies nothing overrides
  `drop_if_unsupplied`; `StateItemDescriptor%drop_unsupplied` removes those
  entries after `resolve_deferred`. Only VerticalGrid does this, so a
  2D item in a component with no vertical grid stays valid. Geometry stays
  DEFERRED.
- `harvest` does not read `vgrid`: no DEFERRED VERTICAL_GRID is left
  by then.
- `VerticalStaggerLoc`'s `==` treats MIRROR as a wildcard; the factory uses
  `is_none()`.
- `write_info` writes `vgrid=` through `MAPL_FieldSet` /
  `MAPL_FieldBundleSet`; `is_structural()` is `.true.`. `FieldGet` finds the
  grid by id, so the grid must be known to the vertical grid manager.
- When both entries hold a grid object, `needs_extension_for` uses the
  legacy rule: no mismatch if the ids are equal or
  `export%matches(import)` (two Basic grids with the same level count
  match). Otherwise it compares ids, then dimension sets.
- The single-overlap `build_transform` builds a
  `VerticalColumnRegridTransform` when both grids have a column
  coordinate for the shared dimension (`VerticalGrid%has_column_coordinate`;
  only `FixedLevelsVerticalGrid` says yes). Two Basic grids with different
  level counts are incompatible; a model grid, or a side with no grid
  object, is reported unsupported (`VerticalGridCharacteristic.F90:286-336`).
  A Basic grid names no dimension (`<unknown>`), so a Basic against a
  fixed or model grid of another level count has no common dimension and
  fails (as legacy does), not the INCOMPATIBLE status.
- `covered_kinds` claims `VERTICAL_ORIENTATION` when both sides carry it,
  because the column regrid also flips; stagger is never covered
  (`:341-352`).
- `build_transform_for_item` adds the item checks: items other than a
  Field or a VECTOR (so a plain FIELDBUNDLE and a VECTORBRACKET) and a
  non-CENTER stagger are unsupported. The regrid takes R4 or R8 fields,
  both of one kind. A VECTOR gets the same Transform; at compute it
  regrids the members one by one with one weight build. A BRACKET never
  reaches this step as a bundle: the time interpolation makes it a Field
  first.
- When a later kind in the chain is unsupported (for example a stagger
  step after the regrid), the regrid link already built stays in the
  forward network with no successor; nothing pulls it, so its Transform
  never runs.
- `StateItemDescriptor` no longer has `declared_vertical_grid`;
  materialization takes the vertical grid only from the
  node's characteristic (no owner fallback).
- Test fixtures that want a 2D item set `vertical_stagger = NONE`
  (`make_var` does).
- A mirror on anything but an import or an expression export is rejected by
  the generic rule (A21), not by a VerticalGrid check.

## VerticalStagger as implemented

A structural kind with a DEFERRED value and no built-in default.

| Input | Shape | Entry |
|---|---|---|
| CENTER, EDGE or an explicit NONE | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE | SPECIFIED |
| `VERTICAL_STAGGER_MIRROR` | same | MIRRORED (mirror only on an import or expression export: generic rule, A21) |
| `DEFERRED_VERTICAL_STAGGER` (explicit marker, `vertical_dim_spec: deferred`; plain exports and internals) | same | DELEGATED, no value, never takes the component's NONE |
| unallocated or `VERTICAL_STAGGER_INVALID`, with `mirror_vgrid` | same | MIRRORED |
| unallocated or `VERTICAL_STAGGER_INVALID`, otherwise | same | DEFERRED |
| nothing declared | EXPRESSION | MIRRORED (the §2.4 allowlist case) |
| `VERTICALGRID` composite | STATE | none |
| any | SERVICE, other STATE, WILDCARD | none |

- `parse_var_specs` passes `VERTICAL_STAGGER_INVALID` when the YAML has no
  `vertical_dim_spec`; the factory treats that as undeclared.
- `CharacteristicDefaults` carries `component_scope` (set by GEOM_B, so
  "no vertical grid" means the component has none, not that it is unknown)
  and `vert_stagger` (harvested from a Field, or a bundle, that recorded
  `vert_staggerloc`: a populated bundle is read from its first member, a
  memberless one from its own Info, as ExtData fills it; `MAPL_FieldGet` and
  `MAPL_FieldBundleGet` return `VERTICAL_STAGGER_INVALID` for one that never
  recorded it).
  `resolve_deferred` takes the harvested value first; otherwise, for an
  entry without the marker, a component-scope default with no vertical grid
  gives SPECIFIED NONE (a default, not a declaration); otherwise the entry
  stays DEFERRED until harvested, or freeze fails. `drop_if_unsupplied` is not
  overridden: a DEFERRED stagger is never dropped.
- An explicit NONE stays SPECIFIED NONE even though VerticalGrid has no
  entry for it, so a 2D export still mismatches a 3D import.
- `needs_extension_for` compares `to_string()` values because
  `VerticalStaggerLoc`'s `==` treats MIRROR as a wildcard.
- `write_info` writes `vert_staggerloc=` in the STRUCTURAL phase only.
- `wants_harvest` is true for a DEFERRED entry and for a declared
  SPECIFIED one (not for the NONE a component default gave, and not for a
  marked entry once filled: what it took is the provider's value, kept
  after the first fill, so a later different record neither conflicts nor
  replaces it). A declared
  entry that differs from the recorded stagger keeps its value and latches
  a conflict (`resolution_conflict`), raised at freeze by
  `StateItemDescriptor%check_conflicts` for every node, consumed or not:
  "vertical stagger: item <comp>:<item> declares X but its provider
  recorded Y; declare 'vertical_dim_spec: deferred' to take the provider's".
  Nothing recorded (INVALID) never fills or conflicts.
- Test fixtures that build a `VariableSpec` by hand must set
  `vertical_stagger` for the item to settle in a component with a grid.

## VerticalOrientation as implemented

A structural value kind: the vertical index order (UP or DOWN). Legacy
calls it alignment. It is independent of VerticalStagger.

| `vertical_alignment` | Shape | Entry |
|---|---|---|
| `upward` / `downward` | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE, EXPRESSION | SPECIFIED UP / DOWN |
| `mirror` | same | MIRRORED (mirror only on an import or expression export: generic rule, A21) |
| unallocated or `with_grid`, item has a `vertical_grid` | same | SPECIFIED with that grid's `get_coordinate_direction()` |
| unallocated or `with_grid`, with `mirror_vgrid`, or EXPRESSION | same | MIRRORED |
| unallocated or `with_grid`, otherwise | same | DEFERRED |
| any, `vertical_stagger` NONE; `VERTICALGRID` composite | | none |
| any | STATE, SERVICE, WILDCARD | none |

- `resolve_deferred` takes the direction from the component's vertical grid
  (`CharacteristicDefaults` already carries it). `drop_if_unsupplied` drops
  a DEFERRED entry when the component has no vertical grid.
- Comparison reads only the two direction values, never a `VerticalGrid`.
- `write_info` writes `vert_alignment=` in the STRUCTURAL phase for
  SPECIFIED entries only; `with_grid` is never written because the value is
  already resolved.
- A MIRROR stagger does not imply a mirrored orientation.
- `build_transform` builds a `VerticalFlipTransform` (index reversal,
  Field or VECTOR bundle, R4 and R8); `build_transform_for_item` reports
  other item classes unsupported. The bundle forms create their output
  members at compute from the output bundle's level count, vertical grid,
  stagger and alignment (`ensure_vertical_output_members`), which is why
  `write_info` records the alignment on a memberless bundle too.
- `parse_var_specs` reads the `vertical_alignment` key into
  `VariableSpec%vertical_alignment` (also set by `GridCompAddSpec`). The
  `vertical_alignment_*` scenarios carry real orientations. When the
  vertical grids also differ, the `VERTICAL_GRID` step covers the
  orientation (`covered_kinds`), so one column regrid handles both; the
  chain shows only `[vertical]`. `vertical_orientation_flip` is the
  orientation-only case (one shared grid, different `vertical_alignment`)
  and builds `[orientation]`.
- The resolved direction is written, not `with_grid` (owner-accepted
  deviation from legacy; readers resolve either against the same grid). A
  SPECIFIED entry whose direction is neither up nor down fails the write.

## HorizontalDimsSpec as implemented

A structural value kind: GEOM (the item spans the horizontal geometry) or
NONE (`dims: z`, no horizontal dimensions). It was part of
`GeometryCharacteristic`; it is now its own kind.

| Input (`VariableSpec%horizontal_dims_spec`) | Shape | Entry |
|---|---|---|
| GEOM (default) or NONE | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE | SPECIFIED with the value |
| MIRROR | same | MIRRORED, no value (mirror only on an import or expression export: generic rule, A21) |
| any | EXPRESSION, SERVICE, STATE, WILDCARD | none |

- Comparison is plain equality. GEOM vs NONE in either direction is a
  mismatch, and `build_transform` reports
  `BUILD_TRANSFORM_INCOMPATIBLE` (no Transform can change it). The
  connection is reported in `connection_conflicts` as
  `incompatible HORIZONTAL_DIMS_SPEC: export <signature>, import
  <signature>`; the component's other connections still resolve.
- `write_info` writes `horizontal_dims_spec=` through `MAPL_FieldSet` in
  the STRUCTURAL phase (it decides the grid-to-field map at completion). A
  bundle has nothing to write: the bundle setter has no such keyword.
- Mirror. `HORIZONTAL_DIMS_MIRROR` (YAML `dims: mirror`) is a member of
  the `HorizontalDimsSpec` enum, not a value to compare: the characteristic
  built from it is MIRRORED with no value, so an import adopts the
  export's spec (`PAIR_ADOPT`). An export or internal carrying it is
  rejected by the generic rule (A21).
  Legacy `GeomAspect` treats it as agreeing with any spec (its
  `connect_to_export`, which would copy the export's, has no production
  caller); field creation asserts GEOM or NONE.
- **Uncompared Geometry.** For a NONE item the Geometry factory builds the
  entry with `compared=.false.`: UNCHECKED instead of SPECIFIED or
  DEFERRED, so two NONE items connect across different horizontal grids.
  Field creation still needs a geom, so the entry may carry one:
  `write_info` writes an UNCHECKED Geometry only when it holds a geom, and
  `resolve_deferred` (now offered to UNCHECKED entries too) fills one that
  has none from the component default. A `mirror_geom` import fed by a NONE
  export adopts its UNCHECKED entry (design A20). This gives UNCHECKED a second meaning
  for Geometry only; design.md §3.3 records it.
- Extension order: every shape order that lists GEOMETRY puts this kind
  just before it (`ItemShapeCharacteristic%get_extension_order`). With NONE
  the Geometry never mismatches, so the order does not matter yet.
- Legacy `GeomAspect%matches` is true for two NONE items without comparing
  geom or geom_id, so legacy builds no regrid across different horizontal
  grids (`Test_Aspects`). A MIRROR spec still compares geoms.
- Test: scenario `graph-scenarios/dims_z_field` (children on different
  horizontal grids), plus unit tests for the pair outcomes and the factory.

## StandardName as implemented

| Input (`VariableSpec%standard_name`) | Shape | Entry |
|---|---|---|
| allocated, not `'<unknown>'` | FIELD | SPECIFIED with the value |
| unallocated or `'<unknown>'` | FIELD | UNCHECKED, no value |
| any | every other flag, including BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE, EXPRESSION | none |

- Own shape set (design §4.3): only FIELD carries a standard name. Before
  this task the entry was inserted for any shape that declared one and
  omitted otherwise; the differences are that an undeclared FIELD now has
  an UNCHECKED entry, and a declared name on another shape is dropped. A
  shape with no entry is never compared (one-sided absence, design §2.6).
- The subclass no longer reads `CharacteristicStatus`: the UNCHECKED
  escape in `needs_extension_for` is gone, and `resolve_pair` makes
  UNCHECKED match. `needs_extension_for` is plain string inequality.
- Never DEFERRED. MIRRORED only through the `MAPL_STRING_MIRROR`
  sentinel (see StringMirror below). Legacy absent-means-mirror: none
  (`StandardNameAspect` is UNCHECKED when absent).
- `write_info` writes `standard_name=` through `MAPL_FieldSet` /
  `MAPL_FieldBundleSet` in both phases: it is not a `FieldDelta` trigger
  and is not a creation input, so `is_structural()` stays `.false.`.
  UNCHECKED writes `UNKNOWN_STANDARD_NAME` (`'<unknown>'`), as units do.
- `build_transform` reports unsupported and stays so (B3-IncompatibleSweep
  left it out): legacy `StandardNameAspect%matches` connects two different
  names with a warning in the default PERMISSIVE `ValidationMode` (the
  export's name wins) and rejects them only in STRICT mode, so it fails the
  "legacy rejects every mismatch" test. Its graph behavior is task
  B3-StandardNameValidation (tasks.md 3.27).
- Not reproduced from the legacy aspect: the warning when only one side
  declares a name, and the `ValidationMode` strict/permissive severity
  (they were already absent from the characteristic). Field-dictionary
  validation of the name stays in `VariableSpec` construction.

## StringMirror as implemented

A shared sentinel, not a characteristic of its own. `VariableSpec` exports
`MAPL_STRING_MIRROR = '<mirror>'`; YAML spells it `standard_name: "<mirror>"`
(written quoted).

- `make_VariableSpec` does not store the sentinel. It sets
  `standard_name_mirror = .true.` and leaves `standard_name` unallocated.
  The legacy readers (the FieldDictionary lookup, `StandardNameAspect`,
  `split_name` on vectors) therefore never see the literal string. An
  unallocated name makes the FieldDictionary lookup fall back to the
  `short_name` alias, so units and long_name still default on the import.
- The StandardName factory maps the flag to MIRRORED; an export or internal
  carrying it is rejected by the generic rule (A21). Only FIELD carries the
  entry, as for every standard-name case.
- Against an export with no declared name (UNCHECKED), the mirrored import
  becomes UNCHECKED: there is nothing to copy and nothing is compared. This
  is the generic (UNCHECKED, MIRRORED) rule in the descriptor, for all kinds.
- LongName (B3-LongName) reuses the same sentinel and the same rule; see
  LongName below.
- A `MAPL_STRING_MIRROR` request on an export or internal is rejected by the
  generic rule (A21), in `make_VariableSpec` and after the factory loop.

## LongName as implemented

A descriptive, never-compared kind: `needs_extension_for` is always false
and `build_transform` is the unsupported stub, so a connection never needs
a step for it.

| Input | Shape | Entry |
|---|---|---|
| `MAPL_STRING_MIRROR` (`long_name_mirror`) | FIELD, EXPRESSION | MIRRORED (imports only; elsewhere: generic rule, A21) |
| `long_name` allocated, even empty | same | SPECIFIED with the value |
| unallocated, not an import (export, internal), `standard_name` declared and not `'<unknown>'` | same | SPECIFIED with the standard name |
| unallocated, otherwise (including every import) | same | UNCHECKED, no value, writes nothing |
| any | every other flag (BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE, STATE, SERVICE, WILDCARD, ...) | none |

- Own shape set (design §4.3): legacy passes `long_name` only to
  `FieldClassAspect` and `ExpressionClassAspect`. A bundle can still be
  written by hand: `write_info` accepts a Field or FieldBundle handle.
- Default chain (design A8): declared, then the field dictionary (applied
  by `make_VariableSpec` before any factory runs), then the
  StandardName value. The last step applies to every intent except IMPORT
  (export and internal); legacy has no standard-name fallback, so this is
  a deliberate difference. An import with no `long_name` stays UNCHECKED
  and writes nothing. Legacy inherits the export's value there through
  `connect_to_export` (`mirror_name`); the graph path does not yet (known
  gap, see below). A mirrored `standard_name` is unallocated in the spec,
  so it does not count as declared. A mirrored `long_name` never falls back.
- Legacy absent-means-mirror: an import with no `long_name` inherits the
  export's value in `FieldClassAspect%connect_to_export` (`mirror_name`).
  The graph reproduces it as UNCHECKED, not MIRRORED: an UNCHECKED import
  stays valueless and writes nothing. (The import alias reads the export's
  value because materialization's full STRUCTURAL `sync_to_info` on the
  owning field writes long_name on alias 0.) The exception is an
  import that declares its own `long_name`: that import is SPECIFIED and keeps its value (legacy: dst wins), and so
  does the graph.
- Mirror: `make_VariableSpec` strips `MAPL_STRING_MIRROR` into
  `long_name_mirror`, so no legacy reader sees the string;
  `requests_mirror()` includes it, so an export or internal is rejected by
  the generic rule.
- `write_info` writes `long_name=` through `MAPL_FieldSet` /
  `MAPL_FieldBundleSet` in both phases (not structural). `MAPL_FieldSet`
  stores a field's long_name under the field's own alias; a bundle's is
  bundle-wide (id 0). UNCHECKED writes nothing (design §3.3).
- Per-alias: `is_per_alias()` returns true (added by B3-RestartMode), so
  `populate_one` writes it through `sync_per_alias_to_info` (see
  "RestartMode as implemented"). An UNCHECKED import alias writes nothing and
  keeps whatever `MAPL_NamedAlias` copied from the field (see the gap
  above). A bundle's long_name is bundle-wide (id 0), so a bundle is never written per alias;
  `sync_alias_info` (the per-alias write) reaches only Field aliases, and
  `sync_per_alias_to_info` ignores any other handle; `populate_one` still
  inserts a VECTOR or BRACKET bundle as a named alias, with no per-alias keys.
- `parse_var_specs` already reads `standard_name` and `long_name`; the YAML
  test covers `"<mirror>"` for both.

## RestartMode as implemented

A never-compared, per-alias kind. `needs_extension_for` is always false and
`build_transform` is the unsupported stub (design A15).

| Input (`VariableSpec%restart_mode`) | Shape | Entry |
|---|---|---|
| allocated | FIELD, EXPRESSION | SPECIFIED with the mode |
| unallocated, on any intent | FIELD, EXPRESSION | SPECIFIED `RESTART_REQUIRED` |
| any | every other flag | none |

- Kind `RESTART_MODE_CHARACTERISTIC_KIND` (16), display `RESTART_MODE`;
  factory 13 (`make_restart_mode_characteristic`). Legacy passes
  `restart_mode` only to `FieldClassAspect`, so FIELD only; B3-Expression
  (task 3.12) widened the factory's guard to include EXPRESSION, per
  design §4.3's EXPRESSION row (an EXPRESSION item's `GraphStateItem`
  wraps a Field, so the write_info Field-only assertion still holds).
- Legacy absent-means-mirror: none. An absent mode is `RESTART_REQUIRED`
  (`FieldInfoGetInternal`), and the graph makes that default explicit.
- The source field's mode is never used: every item, import or export, gets
  REQUIRED unless it declares its own. Imports sharing an export may
  differ; each writes its own alias, and the last restart phase wins
  (accepted, A15). There is no `restart_mode` YAML key.
- Because an undeclared mode is SPECIFIED, it is always written. **Known
  limitation:** a mode set directly with `MAPL_FieldSet(restart_mode=)` on a
  field whose spec declares none is overwritten with `RESTART_REQUIRED` when
  the item is populated. No repo code does that; declare the mode on the
  spec instead.
- `write_info` writes `restart_mode=` through `MAPL_FieldSet` in both
  phases (not structural; not a FieldDelta trigger). It fails on any handle
  but a Field: the bundle setter has no `restart_mode`.
- **Per-alias writes.** `StateItemCharacteristic%is_per_alias()` defaults to
  false; RestartMode and LongName return true.
  `StateItemDescriptor%sync_per_alias_to_info(handle, phase)` runs
  `write_info` only for per-alias entries (SPECIFIED or UNCHECKED), and only
  for a Field handle. `populate_one` creates the `MAPL_NamedAlias` (a bundle
  alias is inserted too, but gets no per-alias write), wraps it
  in a `GraphStateItem`, and calls it with `item_id`'s own descriptor.
  `GraphBuilder` names no kind. A full `sync_to_info` is not used there:
  an import's UNCHECKED standard_name would overwrite the export's
  field-wide name.
- `StateItemDescriptor` no longer has `declared_restart_mode` or its
  accessors; the advertise block that captured it is gone.
- INTERNAL items are not populated by the graph yet, so their restart mode
  and long_name are not written.

## Expression as implemented

A never-compared, EXPRESSION-only kind holding the declared expression
string (design §5). `needs_extension_for` is always false and
`build_transform` is the unsupported stub, exactly like RestartMode.

| Input (`VariableSpec%expression`) | Shape | Entry |
|---|---|---|
| any (declared or not) | EXPRESSION | SPECIFIED with the string (empty if undeclared) |
| any | every other flag | none |

- Kind `EXPRESSION_CHARACTERISTIC_KIND` (17), display `EXPRESSION`;
  factory 17 (`make_expression_characteristic`), the only factory gated on
  `spec%itemType == MAPL_STATEITEM_EXPRESSION` rather than a shared
  shape-set helper.
- Always SPECIFIED, never UNCHECKED or DEFERRED: `to_itemtype.F90`
  requires `has_expression` to imply `class: expression` (a YAML
  `expression:` key only makes sense combined with `class: expression`),
  but not the converse, so `spec%expression` can be unallocated on an
  EXPRESSION item built without that key. The factory treats an
  unallocated `expression` the same as a declared empty string (`''`)
  rather than asserting it is always present, because the parser does
  not guarantee it. **Known gap in
  `to_itemtype.F90`** (not fixed by this task): neither copy of the file
  (the stale duplicate at `superstructure/generic/to_itemtype.F90` and
  the live one at `ComponentSpecParser/to_itemtype.F90`) rejects
  `class: expression` with no `expression:` key at parse time.
- No Info key: `write_info` succeeds and writes nothing, so
  `sync_to_info`/`sync_per_alias_to_info` never fail for lacking one.
  `is_per_alias()` is the base default, false.
- `get_signature` is `'expression=' // expression`, used only for
  diagnostics; the characteristic is never compared, so no two
  expressions can mismatch or extend.
- Evaluation is unchanged: `GraphBuilder%run_expression_hook` builds the
  `ExpressionTransform` wiring (design D2); this characteristic only
  carries the string that `StateItemDescriptor%get_expression` returns. `StateItemDescriptor`
  no longer has `declared_expression` or its accessors; the advertise
  block that captured it is gone.
- B3-Expression (task 3.12) also widened the shared `has_field_metadata`
  helper to include EXPRESSION (see UngriddedDims, Attributes, and
  QuantityType/Conservation/Normalization above) and the RestartMode
  factory's FIELD-only guard, closing a gap where an EXPRESSION export
  had no UNGRIDDED_DIMS entry and so silently matched a FIELD import
  that declared ungridded dims.

## QuantityType, Conservation and Normalization as implemented

Three kinds with one shape set and one rule each. Each holds a metadata
value, writes only its own Info key, and has no Transform.

| Input | Shape | Entry |
|---|---|---|
| `VariableSpec%quantity_type` (default `QUANTITY_UNKNOWN`) | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE, EXPRESSION | SPECIFIED with the type; `basis` is `BASIS_NONE` |
| `VariableSpec%conservation`, not mirror (default `CONSERVE_NONE`, not conservable) | same | SPECIFIED with the metadata |
| `VariableSpec%conservation%is_mirror()` | same | MIRRORED, no value |
| `VariableSpec%normalization`, not mirror (default `NORMALIZE_NONE`, scale 1) | same | SPECIFIED with the metadata |
| `VariableSpec%normalization%is_mirror()` | same | MIRRORED, no value |
| any | STATE, SERVICE, WILDCARD, other flags | none |

- Own shape set (design §4.3): the same shapes as Attributes and
  UngriddedDims. Before this task the three kinds were inserted for every
  shape; before B3-Expression (task 3.12), `has_field_metadata` excluded
  EXPRESSION. The factories share `has_field_metadata`.
- Declared value (owner Q9): each factory uses the value the spec declares.
  Legacy `make_QuantityTypeAspect`, `make_ConservationAspect` and
  `make_NormalizationAspect` ignore the spec and always build UNKNOWN,
  CONSERVE_NONE and NORMALIZE_NONE with scale 1 (and legacy's quantity-type
  `update_payload` also wrote a derived `normalization_metadata`, which the
  Normalization aspect then overwrote). This is a parity difference with no
  current user: no `make_VariableSpec` keyword or YAML key sets conservation
  or normalization yet, so they are assigned directly on the spec.
  Field-dictionary defaults for them are future work. Quantity type has all
  three supply paths (next section).
- Value wildcards are not status. QuantityType keeps the legacy rule "equal,
  or either side `QUANTITY_UNKNOWN`; and basis equal, or either side
  `BASIS_NONE`" inside `needs_extension_for`; `build_transform` shares that
  rule: a quantity-type mismatch is INCOMPATIBLE, a basis-only mismatch
  UNSUPPORTED. An undeclared quantity type is SPECIFIED `QUANTITY_UNKNOWN`,
  not UNCHECKED. Conservation and Normalization compare through the metadata
  types' own `operator(==)`.
- Never DEFERRED. QuantityType is never MIRRORED (it has no mirror spelling).
  Conservation and Normalization are MIRRORED when the metadata
  `is_mirror()`; the factory interprets it, the constructors do not.
  `VariableSpec%requests_mirror()` includes both, so a mirror on an export or
  internal is rejected by the generic rule (A21). These two fields have no
  `make_VariableSpec` keyword and are assigned after it runs, so only the
  check after the factory loop in `make_characteristics` reports a mirror
  here (message ends ` (CONSERVATION)` or ` (NORMALIZATION)`). A default
  `ConservationMetadata` is not a mirror; `ConservationMetadata()` with no
  arguments is.
- Legacy absent-means-mirror: `QuantityTypeAspect()` and
  `NormalizationAspect()` with no argument are mirrors, and so are the
  no-argument `QuantityTypeMetadata()`, `ConservationMetadata()` and
  `NormalizationMetadata()`. `ConservationAspect()` is not (it builds
  CONSERVE_NONE, non-mirror). `make_QuantityTypeAspect`,
  `make_ConservationAspect` and `make_NormalizationAspect` always build
  non-mirror aspects, so none of this reaches the graph and none is
  reproduced.
- Mismatch: `build_transform` reports `BUILD_TRANSFORM_INCOMPATIBLE`
  (B3-IncompatibleSweep), as do Attributes and UngriddedDims, so
  `check_graph` needs no new step kind. The one exception is QuantityType's
  basis-only mismatch (same quantity type, two real bases), which reports
  `BUILD_TRANSFORM_UNSUPPORTED`: a conversion can exist. Legacy
  check: the three
  aspects return true from `supports_conversion_general`, but
  `supports_conversion_specific` is true only for matching pairs (or a
  mirror), so a mismatch of two non-mirror values is rejected by
  `StateItemAspect%can_connect_to`. The one branch that could convert is
  `can_connect_to`'s time-dependent branch (it returns the general
  function and ignores `matches`), which leads to `make_transform` (a
  `NullTransform` for quantity type and normalization, a `_FAIL` for
  conservation). No caller sets the time-dependent flag on these three
  (`make_QuantityTypeAspect`, `make_ConservationAspect` and
  `make_NormalizationAspect` never pass it). **Revisit these three kinds
  if a time-dependent quantity type, conservation or normalization is ever
  introduced.**
- `write_info` writes `quantity_type_metadata=`, `conservation_metadata=` and
  `normalization_metadata=` through `MAPL_FieldSet` / `MAPL_FieldBundleSet`,
  in either phase, for SPECIFIED entries only (MIRRORED never reaches it). None
  is structural, none triggers `FieldDelta`, and none is per-alias. Quantity
  type carries `quantity_type` and `basis`; `VariableSpec` has no dimensions or
  molecular weight to carry.
- QuantityType supply paths (`B3-QuantityTypeSuppliers`): (1) the YAML key
  `quantity_type:` in `parse_var_specs`, whose value is a full `QuantityType`
  name, case-folded (`QUANTITY_TEMPERATURE`; no short spellings); an unknown
  value is an error, checked in the parser because `QuantityType(name)` maps
  any unknown string to `QUANTITY_UNKNOWN`; (2) the `quantity_type=` keyword
  of `make_VariableSpec`; (3) harvest: `fill_deferred_from_handle` reads
  `quantity_type_metadata` from the item's Field or FieldBundle into
  `CharacteristicDefaults` (`quantity_type` and `basis` together), and
  `resolve_deferred` takes it for a DEFERRED entry only (the descriptor also
  offers the defaults to UNCHECKED entries, which stay). An absent key reads
  back as a mirror from a Field and as non-mirror `QUANTITY_UNKNOWN` from a
  FieldBundle, and an explicit `QUANTITY_UNKNOWN` says nothing: none is a
  supplied value. A `quantity_type` declared on a shape with no QuantityType
  entry (STATE, SERVICE, WILDCARD) is ignored, like the other
  field-metadata keys. There is no YAML key or keyword for basis; legacy
  `make_QuantityTypeAspect` still ignores the value. Nothing makes an
  undeclared quantity type DEFERRED yet: the factory still gives SPECIFIED
  `QUANTITY_UNKNOWN`, so the harvest only reaches a hand-built DEFERRED
  entry. The harvest visits a node that still has an unresolved or
  incomplete kind, or whose characteristic reports `wants_harvest`, and it
  carries on when the item records no geom yet (empty defaults). So a
  QuantityType can be harvested from a Field or bundle that has no geom.
- Reading back: `MAPL_FieldGet` returns a mirror metadata object for an
  absent quantity-type or normalization key but asserts that the conservation
  key exists, so a test of "not written" seeds the key first.
- Connect: the graph compares and does not copy. Legacy has
  `QuantityTypeAspect`/`ConservationAspect`/`NormalizationAspect%connect_to_export`
  procedures that copy the export's value, but they have no production
  caller: `StateItemSpec%connect_to_export` connects only the CLASS aspect
  (`rules-review.md` §0). The import aliases the export's field, so it reads
  the export's field-wide metadata once it is written. The value wildcards
  (`QUANTITY_UNKNOWN`, `BASIS_NONE`) let an import that declares nothing
  match a more specific export; it stays SPECIFIED `QUANTITY_UNKNOWN` in its
  descriptor. Owner (design A24, R1): no adopt rule.

- Production: `populate_one` calls only `sync_per_alias_to_info`, so these
  field-wide kinds are written only by tests and by materialization.

## Attributes as implemented

| Input (`VariableSpec%attributes`) | Shape | Entry |
|---|---|---|
| any, including the empty default | FIELD, BRACKET, VECTOR, VECTORBRACKET, FIELDBUNDLE, EXPRESSION | SPECIFIED with the names |
| any | every other flag (STATE, SERVICE, WILDCARD, ...) | none |

- Always inserted, even when empty (design §5). Before this task an empty
  set produced no entry, so an import requiring attributes was never
  flagged against an export that declared none; legacy
  `includes([], required)` is a mismatch, and now so is this. The
  comparison needs no new rule: an export without the names the import
  requires is `PAIR_EXTEND`, which can never connect, so it is reported
  as incompatible (`BUILD_TRANSFORM_INCOMPATIBLE`).
- Own shape set (design §4.3): like UngriddedDims, uses
  `has_field_metadata`, not every shape. Before this task the entry was
  inserted for any shape that declared attributes (including EXPRESSION,
  STATE, SERVICE and WILDCARD) and omitted otherwise; B3-Expression
  (task 3.12) later widened `has_field_metadata` to include EXPRESSION.
- The comparison is asymmetric (export must provide everything the import
  requires; extra export names are fine). `resolve_pair` passes the
  export as `this`, so no change was needed.
- Never DEFERRED, MIRRORED or UNCHECKED: there is no mirror sentinel, no
  component-supplied value and no unknown marker. Legacy
  absent-means-mirror: none (`AttributesAspect` is constructed
  non-mirror and cannot mirror).
- `write_info` writes nothing and succeeds, in both phases and for any
  handle kind: attributes have no Info key (legacy
  `AttributesAspect%update_payload` is a no-op, and the `FieldSet`
  `attributes` dummy is unused). `is_structural()` stays `.false.`.
- Scenarios: no ESSENTIAL scenario changed. `MAPL.generic.scenarios.pending`
  fails the same 114 checks (`history_1`, `service_service`,
  `service_with_options`, `statistics`, `statistics_real`) at HEAD and
  with this change.

## ItemShape as implemented

| Input (`VariableSpec`) | Shape | Entry |
|---|---|---|
| `itemType`, optional `state_item_variant` | every shape | SPECIFIED with the class and the variant if declared |

- Factory `make_item_shape_characteristic` (factory 11); the old
  block that inserted it for FIELD, BRACKET, VECTOR and VECTORBRACKET only
  is gone. `declared_item_type` stays: the
  `GraphBuilder` gates still read it (design §6.1 wants a generic
  `shape()` accessor for them; not done here).
- Matrix (design §4.3, legacy `matches` / `supports_conversion_specific`):
  FIELD, FIELDBUNDLE and STATE match themselves and WILDCARD; VECTOR and
  SERVICE match themselves; BRACKET -> FIELD builds
  `BracketTimeInterpolationTransform`; EXPRESSION -> FIELD matches (no
  shape step; evaluation is per consumer, design Q2, and a consumer that
  differs shows up as a non-shape mismatch until B3-Expression);
  VECTORBRACKET -> VECTOR is `BUILD_TRANSFORM_UNSUPPORTED` (no
  time-interpolation step yet); every other pair, including
  VECTORBRACKET -> VECTORBRACKET, is `BUILD_TRANSFORM_INCOMPATIBLE` and
  is reported as a connection conflict.
- `get_extension_order(goal, rc)` returns the design §4.2 list for the
  shape (GEOM variant: GEOMETRY; VERTICALGRID variant: VERTICAL_GRID).
  BRACKET/VECTORBRACKET use the non-time-dependent list only (owner Q4).
  STATE and WILDCARD return an empty list (owner Q5). `goal` is unused.
- Ordering happens in `resolve_characteristics` (`order_mismatched`), so
  every caller, including `find_mismatched_characteristics`, gets ordered
  kinds and `GraphBuilder` names no kind. Each step takes the first
  mismatched kind in the current tip's shape order, else the first
  remaining kind by `to_string()`. After the ITEM_SHAPE step the tip's shape
  is the import's, so the rest follow that order (BRACKET -> FIELD puts
  units after the shape step). Each step replaces its `covered_kinds` on the tip.
- `GraphStateItem%ordering` and `characteristic_ordering_table` are
  deleted; their tests are replaced by one golden test per shape in
  `Test_StateItemCharacteristicSubclasses` and ordering tests in
  `Test_ExtensionResolution`.
- `write_info` is minimal, like legacy (which never tags class payloads).
  It writes `state_item_variant=` only when a variant was declared
  (VERTICALGRID, GEOM), on a Field, FieldBundle or State. It writes
  `fieldBundleType=` for BRACKET, VECTOR, VECTORBRACKET and SERVICE
  bundles in the STRUCTURAL phase only (legacy sets it at
  `MAPL_FieldBundleCreate`). It writes nothing else. Reason: an EXPRESSION
  or a BRACKET -> FIELD node is materialized as a plain Field, and tagging
  it with its declared class would fail a FIELD kind check in
  `bind_port` or `MethodGraphNode%bind_argument`.
  `CompositeStateMaterialization` and `GeomProxyField` still call the
  setters directly.
- Standard name after BRACKET -> FIELD: not checked. Legacy copies no
  name (only the CLASS aspect is connected); the import reads the
  export's field-wide standard_name through the shared field. A BRACKET
  has no StandardName entry, so the graph matches legacy PERMISSIVE mode. Strict-mode checking waits for a graph validation mode.
- Scenarios: no ESSENTIAL scenario changed, and the "no registered extension
  provider" warnings are identical to a clean HEAD baseline.
  `MAPL.generic.scenarios.pending` fails the same 114 checks with identical
  messages at HEAD and with this change.

## Extension chains and materialization

- `covered_kinds(tip, goal)` defaults to the characteristic's own kind.
  An override must include its own kind and return only kinds present in
  both `tip` and `goal`. `build_chain` replaces every covered kind in the
  tip with the goal's value, and the extension node's descriptor is the
  tip after its step.
- `build_chain` calls `build_transform_for_item(goal, tip, ...)`, which by
  default calls `build_transform`. Override it only when the Transform
  handles some item shapes and not others (Geometry: Field, VECTOR and
  BRACKET; every other class reports unsupported).
- Materialization creates an empty field, calls
  `descriptor%sync_to_info(STRUCTURAL)`, runs `MAPL_FieldEmptyComplete`,
  and sets `allocation_status` to `ALLOCATED`. A new characteristic must
  write in `write_info` (STRUCTURAL) whatever `FieldEmptyComplete` needs.
- `is_complete()` (default `.true.`) feeds
  `StateItemDescriptor%get_incomplete_kinds` and `check_materializable`
  (`incomplete_characteristic:<KIND>`) and the harvest loop.
- `harvest(handle, defaults)` (default no-op) fills the characteristic
  from a realized field; `VerticalStagger`, `QuantityType`, `Geometry`
  (the regrid method a provider recorded) and `UngriddedDims` (the dims a
  provider recorded) override.
- `wants_harvest()` (default `.false.`) makes the harvest visit a node whose
  kinds are all resolved and complete, so a settled entry can still take a
  recorded value. `Geometry` returns true while a compared entry holds no
  regridder param; `UngriddedDims` while an entry is DEFERRED or SPECIFIED.
  Such a kind takes the value in its own `resolve_deferred` (which the
  descriptor calls for SPECIFIED entries too) and keeps a value the entry
  declared; UngriddedDims latches a conflict instead.
- `resolution_conflict(item_name)` (default `''`) is an error a kind found
  while taking a component-supplied value; `check_conflicts` raises the first
  one at freeze.
- `descriptor%get_expression` returns the expression string;
  `add_expression_result_defaults` adds the creation defaults for an
  expression result.
