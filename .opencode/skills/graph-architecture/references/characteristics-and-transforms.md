# Characteristics and Transforms (graph core)

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` sections: 1.1 "Characteristics" and "Transforms" parts. Headings keep the old section numbers.

#### Characteristics (`graph/characteristics/`)

Description axes of a state item, compared for mismatch detection and
(where a provider exists) repaired by a `Transform`.
`StateItemCharacteristic` (abstract; `ValueCharacteristic` and
`ReferenceCharacteristic` subtypes) has deferred `get_kind`,
`needs_extension_for`, `build_transform`, `get_signature`, and a
`CharacteristicStatus` (`INVALID`, `SPECIFIED`, `MIRRORED`, `UNCHECKED`,
`DEFERRED`). Value constructors set `SPECIFIED`; a default-initialized
characteristic is `INVALID`.

Status is resolved generically in `StateItemDescriptor.F90`
(`resolve_pair`, `resolve_characteristics`, `resolve_descriptors`) from
the two statuses alone; `needs_extension_for` runs only when both sides
are `SPECIFIED`. A `MIRRORED` import adopts the export's value
(`resolve_descriptors`, used by `resolve_one` and the inout-borrower
path); a `MIRRORED` export matches only via the (item type, kind)
allowlist (`is_mirrored_export_allowed`: EXPRESSION x GEOMETRY /
VERTICAL_GRID / VERTICAL_STAGGER / VERTICAL_ORIENTATION / TYPE_KIND). Each
entry also has `declared_wins` (see the Expression paragraph below);
`get_consumer_adopted_kinds` returns the kinds and the flags. Status conflicts are reported as
unsupported connections; `INVALID` is a `_FAIL`. A pair with a `DEFERRED`
side (`PAIR_WAIT`) is neither wired nor reported: its import is left
unsettled and `resolve_connections` retries it on a later ACCEPT_TRANSFER
pass (`OuterMetaComponent` `begin/end_connection_pass`,
`note_import_settled`; the once-only gate closes only when nothing waits). A kind on only one side
is not compared. At freeze, `run_graph_freeze_hook` calls
`StateItemDescriptor%check_resolved` on every owned `StateItemNode` and
reports any `DEFERRED`/`INVALID` entry through `report_if_failed`.
An export is skipped unless `StateItemNode%has_subscribers()`: the flag is set
when a connection, callback, wildcard import, inout borrower or expression
first pairs an import with the export, before the pair's outcome is known, so
an export whose pair is still waiting is checked. Imports are always checked.
A `DEFERRED` value is filled in two ways: `resolve_deferred` offers the
component's default geom (`CharacteristicDefaults`) at GEOM_B (the descriptor offers
it to every `DEFERRED`, `UNCHECKED` and `SPECIFIED` entry; each override stays
status-guarded except `VerticalOrientationCharacteristic`, whose `SPECIFIED` entry
learns that the component grid is Basic, and the two read-back kinds below,
which take a recorded value into a `SPECIFIED` entry that holds none), and
`graphbuilder_harvest_deferred` (at the start of the connect hook) reads
the geom, vertical stagger, quantity type/basis, regridder param and
ungridded dims the component's own phase
set on the item's exported or internal field/bundle, read-only (the item's
handle is not bound); imports are skipped. A bundle's geom is not kept as
ESMF returns it (the bundle's own wrapper, which ESMF frees when the bundle
goes empty): `get_unowned_geom` replaces it by the factory geom
(`UnownedGeom.F90`). An item with neither stays `DEFERRED`
and freeze reports it.
`fill_deferred_from_handle` reads the geom of a memberless bundle from the
geom its Info records (`MAPL_FieldBundleGet` `geom=`; ExtData sets it on the
bundle it fills). With no geom found it returns, unless a characteristic
`wants_harvest`: then it goes on with empty defaults, so the other kinds (for
example QuantityType) are harvested from a geom-less Field or bundle too.
A `DEFERRED` characteristic that nothing supplied is converted to
`UNCHECKED` by `StateItemDescriptor%fallback_unsupplied_deferred` when
`is_deferred_fatal()` is false (`QuantityType` only, see below). The
connect hook and `graphbuilder_resolve_connections` (own component and
every descendant) both apply it, idempotently, before resolving; one
summary `GraphResolutionEntry` per kind that fell back (count plus the
first 5 item names) is logged by the hook.
`MAPL_TYPEKIND_MIRROR` advertises a valueless `MIRRORED` TYPE_KIND entry
(set by the `VariableSpec` factory, not by the characteristic constructor).

Extension chains: `StateItemCharacteristic%covered_kinds(tip, goal)`
(default: its own kind; the result includes its own kind and only kinds
present in both maps) names the kinds one repair step settles.
`VerticalGridCharacteristic` overrides it: when both maps hold
`VERTICAL_ORIENTATION` the step covers it too, because the column regrid
writes the import's orientation.
`build_chain` keeps a tip map per step, replaces every covered kind with
the goal's value, and skips later mismatches the tip already covers. An
extension node's descriptor is the tip after its step;
`intermediate_node_ids` has one entry per step. Materialization reads
each link's own descriptor.

Materialization: `materialize_field_extension(graph, node_id [, name
[, with_members]], rc)` creates an empty field, calls the node's
`sync_to_info(STRUCTURAL)`, runs `MAPL_FieldEmptyComplete`, and sets
`allocation_status` to `ALLOCATED`. A characteristic must therefore write in `write_info`
(STRUCTURAL) whatever `FieldEmptyComplete` needs. Geom and vgrid come
only from the descriptor; `GraphBuilder` names no characteristic kind or
concrete characteristic type. The descriptor's `fill_value` (recorded by
`advertise_one` for every intent, applied only from the export's) is set on
the field after `FieldEmptyComplete`. `rebuild_field_extension(graph,
node_id, rc)` runs the same build for a node whose payload is already a
Field.
A node's Field is built in three steps on one object: `create_field_extension`
(empty Field, `allocation_status` `CREATED`), `describe_created_field`
(geometry written, ESMF GRIDSET) and `complete_field` (`FieldEmptyComplete`,
fill value, `ALLOCATED`). `materialize_field_extension` completes a CREATED
Field in place and is a no-op for any other existing Field;
`rebuild_field_extension` is a no-op on a created Field. "Graph-created"
means status `CREATED` and an original Field (alias id 0), so a legacy Field
that carries the same status key is not mistaken for one
(`payload_is_created` in `ExtensionMaterialization.F90`).
A node whose descriptor declares a VECTOR or BRACKET goes through the same
statuses with a `FieldBundle` of that type (`is_bundle_class`, `new_bundle`,
`complete_bundle`, `create_members`).
`create_bundle_extension` makes the empty `CREATED` bundle (alias id 0, with
the vector basis, default `NS`, or `bracket_updated`);
`materialize_field_extension` completes a `CREATED` bundle in place: the
descriptor is written, then, when `with_members` is true, a VECTOR gets two
members named for the components and a BRACKET `bracket_size` members (a
missing `bracket_size`, or more than 2, fails), each a complete Field with
units, typekind, geom and fill value (`create_members`); the status becomes
`ALLOCATED`. A completed bundle is left alone. A chain link is
completed without members: the Transform that fills it creates them at
compute. `payload_is_created` is true for such a bundle (an original, with
an allocation status in its Info) as for a Field.
`advertise_one` creates the Field at advertise for INTERNAL, EXPORT and
IMPORT nodes of FIELD class when graph mode is not `REGISTRY`, and the empty
bundle (`create_bundle_extension`) for every VECTOR item and for a BRACKET
export, whichever way the user-state switch is set. A BRACKET import or
internal gets none (a bracket exists only for ExtData, as an export).
Composites, expressions, services, state items and plain FIELDBUNDLEs get
no payload. A declared name
containing `/` gets a Field or bundle named by the part after the last slash.
`make_characteristics` records a VECTOR's `vector_basis_kind` and component
names (split from a `(n1,n2) suffix` standard name; none when there is no
tuple) and a BRACKET's `bracket_size` as plain descriptor attributes, like
`fill_value`: never compared or mirrored, only used to shape the members.
`StateItemCharacteristic%is_complete()` (default `.true.`) feeds
`StateItemDescriptor%get_incomplete_kinds` and `check_materializable`
(failure reason `incomplete_characteristic:<KIND>`). `harvest(handle,
defaults)` (default no-op; `VerticalStagger`, `QuantityType`, `Geometry` and
`UngriddedDims` override) fills characteristics from a realized field; the
harvest loop also visits nodes with incomplete kinds, and nodes where
`StateItemDescriptor%wants_harvest()` is true. `StateItemCharacteristic%wants_harvest()`
(default `.false.`) says that a settled, complete entry may still take a
value the component recorded on its realized item; the descriptor's version
is true when any characteristic's is. `Geometry` returns true while a
compared entry holds no regridder param, `UngriddedDims` while a `SPECIFIED`
entry holds no dims. `GraphBuilder` names no kind: it asks the descriptor.
`descriptor%get_expression`
returns the expression string; `add_expression_result_defaults` adds the
creation defaults (GEOM `horizontal_dims_spec`) for an expression result.

Info writes: `StateItemDescriptor%sync_to_info(handle, phase)` calls
each SPECIFIED/UNCHECKED characteristic's `write_info` (phases
`SYNC_PHASE_STRUCTURAL`, `SYNC_PHASE_DESCRIPTIVE` and
`SYNC_PHASE_ADVERTISED`; `is_structural()` kinds are skipped in both
non-STRUCTURAL phases; ADVERTISED is for
a Field that is only created, and
`PhysicalUnits` writes `units` in STRUCTURAL and ADVERTISED only). Every kind with a factory overrides
`write_info` (`Attributes` as a no-op: no Info key). The base version
fails, so a new kind without one fails `sync_to_info` loudly. Only `populate_one` calls into it, through `StateItemDescriptor%sync_per_alias_to_info` (entries whose `is_per_alias()` is true: `RestartMode`, `LongName`); extension and export field materialization calls
`sync_to_info(STRUCTURAL)` on the node's own descriptor. An import with no declared `long_name` inherits the export's: the owning field's alias-0 entry is written by the full STRUCTURAL sync. Factories live in
`specs/VariableSpec/make_characteristics.F90`: the type-bound
`VariableSpec%make_characteristics` loops over a registry of per-kind
factories (so far units, typekind, ungridded dims, geometry, vertical grid, vertical stagger, vertical orientation, horizontal dims spec, standard name, attributes, item shape, long name, restart mode, quantity type, conservation, normalization and expression). Procedure: `docs/graph/adding-a-characteristic.md`.

| Characteristic | Kind constant | `build_transform` today |
|---|---|---|
| `PhysicalUnits` | `PHYSICAL_UNITS_CHARACTERISTIC_KIND` | Real: `UnitsConverterTransform`, for a Field or, member by member, a VECTOR bundle (only VECTOR reaches it: plain FIELDBUNDLE links are refused at materialization) |
| `TypeKind` | `TYPE_KIND_…` | Real: `TypeKindConverterTransform`, for a Field or, member by member, a VECTOR bundle (only VECTOR reaches it: plain FIELDBUNDLE links are refused at materialization) |
| `ItemShape` | `ITEM_SHAPE_…` | Every shape. Real for `BRACKET`→`FIELD` only (`BracketTimeInterpolationTransform`); `VECTORBRACKET`→`VECTOR` unsupported; pairs the shape matrix rejects (including `VECTORBRACKET`→`VECTORBRACKET`) are incompatible. Owns `get_extension_order` |
| `Geometry` | `GEOMETRY_…` | Real for a pair that both hold an `ESMF_Geom`, with the param from `select_regridder_param` (the side that declares one, else the default). An id-only pair (component-level geometry wiring) is unsupported; both sides declaring a regridder param is incompatible, checked first (shared by both item paths). Overrides `build_transform_for_item` to dispatch on the tip's `ITEM_SHAPE` item class: FIELD gets `HorizontalRegridTransform`; VECTOR and BRACKET get `HorizontalBundleRegridTransform`; FIELDBUNDLE, VECTORBRACKET, SERVICE, STATE and WILDCARD are unsupported. A tip with no `ITEM_SHAPE` entry (component-level wiring) is not restricted. `get_signature` appends the regridder param's `to_string()`, so imports asking for different methods do not share a chain; the chain reuse key (`chain_key`) is the export node plus the import-side signatures only, so a note on the export does not split chains. Read-back: `harvest` reads `regridder_param_info` from the realized Field or FieldBundle (a provider such as ExtData records it) into `CharacteristicDefaults`, and `wants_harvest` is true while a compared entry holds no param, so a `SPECIFIED` geometry is visited too. `resolve_deferred` takes the harvested param whenever a compared entry holds none (the provider's note wins, as in legacy); an entry that already holds a param keeps it, and two sides each holding a param stay incompatible at `build_transform`. ExtData writes a note for every rule (default BILINEAR with a mask), so an ExtData export always holds a param, and a consumer that declares its own (every History import) is incompatible with it. The note carries a mask built for R4 (`make_EsmfRegridderParam` rebuilds an R4 mask from it); the chain puts GEOMETRY before TYPE_KIND for FIELD and BRACKET, so the regrid runs on the export's R4 data. R8 data given an R4-masked param regrids unmasked without error (`EsmfRegridder%regrid_field` finds no R8 mask), as in legacy |
| `VerticalGrid` | `VERTICAL_GRID_…` | Real: `VerticalColumnRegridTransform`, for a Field or, member by member, a VECTOR bundle (`vcoord_build_transform`, `vcoord_build_transform_for_item`). `needs_extension_for` follows the legacy `VerticalGridAspect%typesafe_matches` rule when both sides hold a grid (no mismatch iff the same id or `export_grid%matches(import_grid)`; a `BasicVerticalGrid` matches any grid with the same level count); two real referenced NodeIds are compared as ids first, and a side holding no grid falls back to the grid id token, then the dimension set. `build_transform` (one shared dimension): both grids hold level values for it (`VerticalGrid%has_column_coordinate`, true only for `FixedLevelsVerticalGrid` and its own dimension) gives the regrid; two Basic grids of different level counts are incompatible; a model grid, or a side with no grid, is unsupported (the graph cannot bind a model grid's PLE/ZLE field as a Transform input). A Basic grid names no physical dimension, so against a fixed or model grid of another level count there is no common dimension and `build_transform` fails (status 1, the value of `BUILD_TRANSFORM_UNSUPPORTED`), which `ExtensionResolution` reports unsupported. `build_transform_for_item` makes an item class other than FIELD and VECTOR (a BRACKET becomes a Field before the vertical step; FIELDBUNDLE, VECTORBRACKET, SERVICE, STATE and WILDCARD are unsupported), and a non-`CENTER` stagger unsupported at connect, when the pair holds both grids; the stagger and holds-both guards apply to a VECTOR as to a Field; a tip with no `ITEM_SHAPE` entry is not restricted. `covered_kinds` adds `VERTICAL_ORIENTATION`. Other overlaps `_FAIL` with distinct messages (no overlap, or more than one) |
| `VerticalStagger` | `VERTICAL_STAGGER_…` | Unsupported — mismatch is detected, repair is a stub: no Transform moves data between level centers and edges (`stagger_build_transform`). A stagger-only mismatch stays unsupported, and a vertical-grid step needs `CENTER` on the tip |
| `VerticalOrientation` | `VERTICAL_ORIENTATION_…` | Real: `VerticalFlipTransform` for a Field or, member by member, a VECTOR bundle (`orientation_build_transform`); `orientation_build_transform_for_item` makes an item class other than FIELD and VECTOR unsupported, and a tip with no `ITEM_SHAPE` entry is not restricted. When the vertical grids also mismatch, the vertical-grid step covers the orientation and no flip step is built. A Basic grid has no direction (`VerticalGrid%carries_direction()` is false for `BasicVerticalGrid`, which stores DOWN only as a placeholder), so an entry on a Basic grid is directionless (private `directionless` flag, `is_directionless()`): `needs_extension_for` is false when either side is directionless, no flip step is built, and the data are copied in the export's level order. `match_warning` logs a connect-time warning only when a Basic side has an explicit alignment opposite to the partner's real direction; a Basic side with no alignment holds `UNSPECIFIED` and never warns. An explicit `vertical_alignment` on a Basic item is still stored and written to the Field but never flips. `descriptor_resolve_deferred` also reaches `SPECIFIED` entries, so an explicit alignment learns that the component grid is Basic (`resolve_deferred`); an entry built from the item's own grid (private `grid_known` flag) is not overwritten. A grid with no direction (a single level) leaves the entry `SPECIFIED` holding `UNSPECIFIED`; `write_info` writes nothing for it, so the Field keeps `with_grid` (`orientation_write_info`). An `INVALID` direction still fails `write_info`. `UNSPECIFIED` against an explicit up or down still compares unequal. `FixedLevelsVerticalGrid%derive_direction` sets a fixed-levels grid's direction from its levels and `physical_dimension` (exact, case-sensitive): `height` and `altitude` increasing = UP, decreasing = DOWN; `pressure`, `depth`, `layer`, any other name or an unset dimension: increasing = DOWN, decreasing = UP; one level is `UNSPECIFIED`; non-monotonic levels fail. `MirrorVerticalGrid` is DOWN (the default in `VerticalGrid.F90`) and `BasicVerticalGrid` stores that DOWN but carries no direction (see above); `ModelVerticalGrid` is DOWN unless its YAML `direction:` is set. So by default a fixed height grid (UP) and a model height grid (DOWN) differ in direction |
| `HorizontalDimsSpec` | `HORIZONTAL_DIMS_SPEC_…` | Incompatible — GEOM vs NONE is detected in both directions and can never connect |
| `Attributes`, `UngriddedDims`, `Conservation`, `Normalization` | `…_CHARACTERISTIC_KIND` | Incompatible — legacy rejects every mismatch of two non-mirror values, so a detected mismatch can never connect |
| `UngriddedDims` (read-back) | `UNGRIDDED_DIMS_…` | Overrides `harvest`, `wants_harvest` and `resolve_deferred`. A `SPECIFIED` entry that holds no dims takes the dims a provider recorded on its Field or FieldBundle Info (read as non-mirror, non-empty; `CharacteristicDefaults` has/get/set `ungridded_dims`). Declared dims are kept, and a `MIRRORED` entry takes nothing. Empty counts as undeclared, so legacy's `update_from_payload` conflict (declared one value, provider another; the payload wins) is not reproduced: the declared value wins. TypeKind has no such read-back: it is never `DEFERRED`, and ExtData declares R4 and records R4 |
| `QuantityType` | `QUANTITY_TYPE_CHARACTERISTIC_KIND` | Incompatible for a quantity-type mismatch; unsupported when only the basis differs (both real bases; `BASIS_NONE` is a basis wildcard, `QUANTITY_UNKNOWN` is not a wildcard): a conversion is possible but not built. Factory status by intent: declared -> `SPECIFIED`; undeclared (or declared `QUANTITY_UNKNOWN`) -> `DEFERRED` on EXPORT/INTERNAL, `UNCHECKED` on IMPORT. `is_deferred_fatal` is `quantity_type_required()` (`ValidationPolicy.F90`, key `field_dictionary: require_quantity_type`, no legacy counterpart; strict validation alone does not set it). An unsupplied one falls back to `UNCHECKED` with one summary warning |
| `Expression` | `EXPRESSION_CHARACTERISTIC_KIND` | Never compared; the declared expression string (`ValueCharacteristic`, no Info key); `build_transform` is the unsupported stub. Only EXPRESSION items carry it. The `UngriddedDims`, `Attributes`, `QuantityType`, `Conservation`, `Normalization` and `RestartMode` factories also give an EXPRESSION item an entry (via `has_field_metadata` / `carries_field_description`), so an EXPRESSION export with ungridded dims against a FIELD import is a connection conflict |
| `StandardName` | `STANDARD_NAME_…` | By validation mode (`ValidationPolicy.F90`, design A25): strict, incompatible; permissive (default), a match with a connection warning (`match_warning`), the export's name wins. FIELD and BRACKET carry it |
| `LongName` | `LONG_NAME_…` | Never compared (`needs_extension_for` is always false); `build_transform` is the unsupported stub |
| `RestartMode` | `RESTART_MODE_…` | Never compared; `build_transform` is the unsupported stub. FIELD only; per-alias |

Other files: `CharacteristicStatus.F90`, `StateItemCharacteristicKind.F90`
(also `MOCK_CHARACTERISTIC_KIND`), `SetSharedCharacteristic.F90` (`set_shared_characteristic(kind, characteristic)` sets that one entry in the node's descriptor; a structural characteristic whose payload is an `ESMF_Field` rebuilds that field from the descriptor through `rebuild_field_extension` (same name, fill value applied; a State or importer holding the old Field is not updated); only direct `StateItemNode` successors are reset, so a transform step feeding a changed import keeps stale state).

"Unsupported" means `build_transform` calls
`report_build_transform_unsupported(rc)` (`StateItemCharacteristic.F90`),
which sets `rc = BUILD_TRANSFORM_UNSUPPORTED` and raises nothing;
`ExtensionResolution` then reports the kind through
`unsupported_characteristics`. A test of a stub-axis mismatch asserts that
status or entry and needs no `@assertExceptionRaised`. A pair that can
never connect calls `report_build_transform_incompatible(rc)` instead
(`rc = BUILD_TRANSFORM_INCOMPATIBLE`, raises nothing).
`ExtensionResolution` returns it through the optional `conflict` argument
(kind plus both `get_signature()` values); `graphbuilder_resolve_connections`
collects it in `connection_conflicts` and the connect hook logs it as a
"connection conflict" warning, apart from the "no registered extension
provider" one. Status conflicts still go to `unsupported_characteristics`.
Any other nonzero rc is a genuine error.

Extension chain nodes (`find_or_build_extension_chain`, every chain)
carry a `StateItemDescriptor`: the export's characteristics plus the
import's values for the kinds converted so far.

Expression items: the EXPRESSION export is a placeholder with no edges
and is never materialized. `graphbuilder_run_expression_hook` is the names
check only (missing name -> unresolved; nested, self-reference or empty
expression -> unsupported); `ACCEPT_TRANSFER` fails on any reported problem
in every validation mode. At connect time `resolve_one_pair` builds one
evaluation per consumer (a result `StateItemNode` plus an
`ExpressionTransform` over the referenced exports) in the connecting
graph, reused through an `EXPREVAL:` resource key. The result copies the
expression's characteristics and takes the consumer's value for each kind in
`get_consumer_adopted_kinds` (the allowlist); a `SPECIFIED` value declared
on the expression wins where `declared_wins` is true (all but `TYPE_KIND`,
so a declared typekind has no effect). The result is then resolved
against the consumer as an ordinary pair. Each input reaches the adopted
kinds through its own extension chain: precision gets real steps, other
adopted kinds are unsupported; a `DEFERRED` adopted value waits. Chains
are built before the transform, so a failing input leaves no evaluation.
`ExpressionTransform` reads every input as a Field, so an input whose declared
item type is not FIELD is reported `unsupported_item_class:<class>` at resolve
time, before any aliasing (`graphbuilder-integration.md`, "Aliasing the legacy export").

#### Transforms (`graph/transforms/`)

`TransformBase`, `Transform` (abstract; `Transform` adds the compute
interface over named ports), `TransformGraphNode` (`get_transformer()`
returns the held `Transform` read-only),
and eight concrete transforms: `UnitsConverterTransform`,
`TypeKindConverterTransform` (both also convert a VECTOR bundle member by
member), `BracketTimeInterpolationTransform` (built by
`ItemShapeCharacteristic%build_transform`), `ExpressionTransform` (built
by the connect-time expression path in `GraphBuilder_ConnectionResolution_smod.F90`, not by a characteristic),
`HorizontalRegridTransform` (Field; built by
`GeometryCharacteristic%build_transform_for_item`),
`HorizontalBundleRegridTransform` (VECTOR and BRACKET bundles; built by the
same method), and the two vertical Transforms below. The horizontal regrid Transform gets its regridder from
`RegridderManager` at the first `compute`, from the bound fields' geoms and
typekinds, and gets a new one when a geom or typekind changes.
`HorizontalBundleRegridTransform` regrids a bundle with one
`Regridder%regrid(fb_in, fb_out)` call, so the two vector components go
through one rotated regrid. It creates the output members at compute (a
clone of each input member on the output geom) and again when the input
member count changes. A regridded VECTOR takes the input `vector_basis_kind`.
A BRACKET is regridded when `bracket_updated` is true, and on the first
compute or after a regridder, geom, typekind or member-set change whatever
the flag says; it also copies the input interpolation weights to the output.
`BundleMemberSupport.F90` (`ensure_output_members`,
`ensure_vertical_output_members`, `copy_bundle_attributes`,
`copy_vector_basis`, `copy_interpolation_weights`) holds the member code the
bundle regrid, the units and typekind converters and the vertical Transforms
share. The horizontal, units and typekind callers use `ensure_output_members`:
they create the output members at compute, one clone of each input member on
the output bundle's geom and typekind, and again when the input member count
differs; a created member takes the output bundle's typekind and units, and
is created on `get_unowned_geom` of the output bundle's geom (normally the
factory geom: removing the old members can free the bundle's own geom, and a
member on a wrapper would be reallocated by a later `MAPL_FieldBundleSet` of
the factory geom, since `ESMF_Geom` equality is handle identity). The
vertical callers use `ensure_vertical_output_members`: a member is also
recreated when its level count, vertical grid, stagger or alignment is not the
output bundle's (a graph-owned VECTOR export has members from connect, and a
reused chain link keeps the members an earlier compute made), and a created
member takes the output bundle's level count, vertical grid, stagger and
alignment instead of the input member's. The chain
links they fill are memberless bundles made by `materialize_extension_chain`
(`graphbuilder-integration.md`, "Resolution coverage by item class"). A units or typekind step never sees a BRACKET: its chain order
(`BRACKET_ORDER`) has neither kind.
`EsmfRegridderParam%to_string` (a deferred `RegridderParam` method; compact
JSON of `make_info`) is what the Geometry
signature, and so the chain key, carries.

`VerticalColumnRegridTransform` (Field or VECTOR bundle, R4 and R8, linear only; copy or
flip when the two grids match (it flips only if both grids carry a direction; a Basic grid does not), otherwise weights between the grids'
column coordinates at level centers, rebuilt when a grid, stagger or
alignment or typekind changes; the transform keeps a single-precision and a double-precision matrix and only the one for the typekind it was built for is current) is built by `VerticalGridCharacteristic%build_transform`,
and `VerticalFlipTransform` (Field or VECTOR bundle, R4 and R8; index reversal for an
orientation-only mismatch) by `VerticalOrientationCharacteristic%build_transform`
(table above). Both have a bundle branch, taken when the input port is bound
to a FieldBundle (`port_is_bundle`, `get_vertical_port_bundle`, both public
in `VerticalFlipTransform.F90`): it ensures the output members
(`ensure_vertical_output_members`), copies the bundle attributes and vector
basis, and runs the Field compute over the member pairs. The regrid builds its
weights once per bundle and reuses them for the other members.

Each side's level values are put in that field's own storage
order, so the weights map stored data to stored data. Import levels outside
the export's range take the end value with one logged warning per weight
build (`build_weights`, `VerticalColumnRegridTransform.F90`). An R8 field
gets R8 weights (`compute_linear_map` is a generic in
`infrastructure/vertical/vertical/VerticalLinearMap.F90` with an R4 and an
R8 overload; the level values are widened to R8). The Transform needs both
fields to have the same typekind and fails a mixed R4/R8 pair at compute,
which is reachable only when the Transform is driven directly: through the
graph the vertical step runs before the typekind step and its output link
keeps the export typekind. A vertical step is
not built for a model grid (no level values the graph can read), a
non-center stagger, or an item class other than FIELD and VECTOR
(a BRACKET reaches the vertical step as a Field; see `known-limitations.md`). A
geometry mismatch on a FIELDBUNDLE, VECTORBRACKET, SERVICE, STATE or
WILDCARD item is likewise unsupported.
