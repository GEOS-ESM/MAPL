# Characteristic status, DEFERRED fill, harvest, Info writes, factories

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` section 1.1 text, split from the former `characteristics-and-transforms.md` (now an index). Per-characteristic rules: `characteristic-details.md`; `build_transform` coverage: `build-transform-coverage.md`; extension chains and materialization: `extension-chains-and-materialization.md`; expression evaluation: `expression-items.md`.

#### Characteristics (`graph/characteristics/`)

Description axes of a state item, compared for mismatch detection and
(where a provider exists) repaired by a `Transform`.
`StateItemCharacteristic` (abstract; `ValueCharacteristic` and
`ReferenceCharacteristic` subtypes) has deferred `get_kind`,
`needs_extension_for`, `build_transform`, `get_signature`, and a
`CharacteristicStatus` (`INVALID`, `SPECIFIED`, `MIRRORED`, `UNCHECKED`,
`DEFERRED`, `DELEGATED`). Value constructors set `SPECIFIED`; a
default-initialized characteristic is `INVALID`.

The status tests live on `CharacteristicStatus` and are forwarded by
`StateItemCharacteristic`; callers use them instead of comparing against the
constants: `is_valid` (anything but `INVALID`), `is_unresolved` (`DEFERRED` or
`DELEGATED`: no value yet, one is expected) and `waits_for_provider`
(`DELEGATED`: only the value harvested from the created item may fill it).
`StateItemCharacteristic` also carries a `filled_in` flag (`is_filled_in`,
`mark_filled_in`; `is_declared_unfilled` is `SPECIFIED` and not `filled_in`, a
declared value a provider's record is still to be checked against). A fill
from a default or a provider's record sets it where a later record must not
be checked against it; not every fill path does (the vertical kinds do).

Status is resolved generically in `StateItemDescriptor.F90`
(`resolve_pair`, `resolve_characteristics`, `resolve_descriptors`) from
the two statuses alone; `needs_extension_for` runs only when both sides
are `SPECIFIED`. A `MIRRORED` import adopts the export's value
(`resolve_descriptors`, used by `resolve_one` and the inout-borrower
path); a `MIRRORED` export matches only via the (item type, kind)
allowlist (`is_mirrored_export_allowed`: EXPRESSION x GEOMETRY /
VERTICAL_GRID / VERTICAL_STAGGER / VERTICAL_ORIENTATION / TYPE_KIND). Each
entry also has `declared_wins` (see `expression-items.md`);
`get_consumer_adopted_kinds` returns the kinds and the flags. Status conflicts are reported as
unsupported connections; `INVALID` is a `_FAIL`. A pair with a `DEFERRED`
side (`PAIR_WAIT`) is neither wired nor reported: its import is left
unsettled and `resolve_connections` retries it on a later ACCEPT_TRANSFER
pass (`OuterMetaComponent` `begin/end_connection_pass`,
`note_import_settled`; the once-only gate closes only when nothing waits). A kind on only one side
is not compared. At freeze, `run_graph_freeze_hook` calls
`StateItemDescriptor%check_resolved` on every owned `StateItemNode` and
reports any `DEFERRED`, `DELEGATED` or `INVALID` entry through `report_if_failed`.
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
`is_deferred_fatal()` is false (`QuantityType` only, see `characteristic-details.md`). The
connect hook and `graphbuilder_resolve_connections` (own component and
every descendant) both apply it, idempotently, before resolving; one
summary `GraphResolutionEntry` per kind that fell back (count plus the
first 5 item names) is logged by the hook.
A `VariableSpec` marks a kind deferred, or delegated for the read-back kinds,
with one `deferred=` argument on `MAPL_GridCompAddSpec`:
`deferred=MAPL_DeferredCharacteristics([MAPL_DEFERRED_TYPEKIND, ...])`
(`specs/DeferredCharacteristics.F90`; markers `DEFERRED_UNGRIDDED_DIMS`,
`DEFERRED_TYPEKIND`, `DEFERRED_VERTICAL_GRID`, `DEFERRED_VERTICAL_STAGGER`,
`DEFERRED_VERTICAL_ALIGNMENT`). The five `*_deferred` logical arguments no
longer exist; the YAML keys are unchanged (`deferred_key`). A new marker is
added as in `docs/graph/adding-a-characteristic.md`.
`MAPL_TYPEKIND_MIRROR` advertises a valueless `MIRRORED` TYPE_KIND entry
(set by the `VariableSpec` factory, not by the characteristic constructor).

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

Other files: `CharacteristicStatus.F90`, `StateItemCharacteristicKind.F90`
(also `MOCK_CHARACTERISTIC_KIND`), `SetSharedCharacteristic.F90` (`set_shared_characteristic(kind, characteristic)` sets that one entry in the node's descriptor; a structural characteristic whose payload is an `ESMF_Field` rebuilds that field from the descriptor through `rebuild_field_extension` (same name, fill value applied; a State or importer holding the old Field is not updated); only direct `StateItemNode` successors are reset, so a transform step feeding a changed import keeps stale state).
