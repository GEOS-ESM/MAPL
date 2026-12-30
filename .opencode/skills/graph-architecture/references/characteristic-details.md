# Per-characteristic rules (what each kind compares, builds and reads back)

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` section 1.1 text, split from the former `characteristics-and-transforms.md` (now an index). The one-line `build_transform` outcome per kind is in `build-transform-coverage.md`; the cells below hold the full text of the former table's third column, unabridged.

Each section is the full former table cell for that kind (kind constants as in the coverage table).

#### `PhysicalUnits`

Kind constant: `PHYSICAL_UNITS_CHARACTERISTIC_KIND`

Real: `UnitsConverterTransform`, for a Field or, member by member, a VECTOR bundle (only VECTOR reaches it: plain FIELDBUNDLE links are refused at materialization). `build_transform` probes the UDUNITS converter, so a pair that cannot convert, or one that includes a placeholder (empty, `<unknown>`, a `$...` name), is reported incompatible at connect rather than failing at compute. The transform leaves undefined cells (`MAPL_UNDEFINED_REAL`, and for R8 also the promoted R4 sentinel) as they are and converts only the defined ones. `build_return_transform` is the inverse step of a callback put chain (`graphbuilder-integration.md`); units is the only kind that opts in.

#### `TypeKind`

Kind constant: `TYPE_KIND_…`

Real: `TypeKindConverterTransform`, for a Field or, member by member, a VECTOR bundle (only VECTOR reaches it: plain FIELDBUNDLE links are refused at materialization)

Overrides `harvest`, `wants_harvest` and `resolve_deferred`. Only an entry marked `DEFERRED_TYPEKIND` (a plain export or an internal) is `DEFERRED`; it takes the typekind its component recorded on its Field or FieldBundle Info (`CharacteristicDefaults` has/get/set `type_kind`; R4, R8, I4, I8 or LOGICAL), and an unrecorded typekind reads back as the mirror sentinel, so the entry stays `DEFERRED` for freeze to report. A declared typekind (the R4 default included) is never harvested. The statistics components mark their `sum_`, `counts_` and similar internals and their exports this way, because they set the typekind themselves from the input in their own realize phase.

#### `ItemShape`

Kind constant: `ITEM_SHAPE_…`

Every shape. Real for `BRACKET`→`FIELD` only (`BracketTimeInterpolationTransform`); `VECTORBRACKET`→`VECTOR` unsupported; pairs the shape matrix rejects (including `VECTORBRACKET`→`VECTORBRACKET`) are incompatible. Owns `get_extension_order`

#### `Geometry`

Kind constant: `GEOMETRY_…`

Real for a pair that both hold an `ESMF_Geom`, with the param from `select_regridder_param` (the side that declares one, else the default). An id-only pair (component-level geometry wiring) is unsupported; both sides declaring a regridder param is incompatible, checked first (shared by both item paths). Overrides `build_transform_for_item` to dispatch on the tip's `ITEM_SHAPE` item class: FIELD gets `HorizontalRegridTransform`; VECTOR and BRACKET get `HorizontalBundleRegridTransform`; FIELDBUNDLE, VECTORBRACKET, SERVICE, STATE and WILDCARD are unsupported. A tip with no `ITEM_SHAPE` entry (component-level wiring) is not restricted. `get_signature` appends the regridder param's `to_string()`, so imports asking for different methods do not share a chain; the chain reuse key (`chain_key`) is the export node plus the import-side signatures only, so a note on the export does not split chains. Read-back: `harvest` reads `regridder_param_info` from the realized Field or FieldBundle (a provider such as ExtData records it) into `CharacteristicDefaults`, and `wants_harvest` is true while a compared entry holds no param, so a `SPECIFIED` geometry is visited too. `resolve_deferred` takes the harvested param whenever a compared entry holds none (the provider's note wins, as in legacy); an entry that already holds a param keeps it, and two sides each holding a param stay incompatible at `build_transform`. ExtData writes a note for every rule (default BILINEAR with a mask), so an ExtData export always holds a param, and a consumer that declares its own (every History import) is incompatible with it. The note carries a mask built for R4 (`make_EsmfRegridderParam` rebuilds an R4 mask from it); the chain puts GEOMETRY before TYPE_KIND for FIELD and BRACKET, so the regrid runs on the export's R4 data. R8 data given an R4-masked param regrids unmasked without error (`EsmfRegridder%regrid_field` finds no R8 mask), as in legacy

#### `VerticalGrid`

Kind constant: `VERTICAL_GRID_…`

Real: `VerticalColumnRegridTransform`, for a Field or, member by member, a VECTOR bundle (`vcoord_build_transform`, `vcoord_build_transform_for_item`). `needs_extension_for` follows the legacy `VerticalGridAspect%typesafe_matches` rule when both sides hold a grid (no mismatch iff the same id or `export_grid%matches(import_grid)`; a `BasicVerticalGrid` matches any grid with the same level count); two real referenced NodeIds are compared as ids first, and a side holding no grid falls back to the grid id token, then the dimension set. `build_transform` (one shared dimension): both grids hold level values for it (`VerticalGrid%has_column_coordinate`, true only for `FixedLevelsVerticalGrid` and its own dimension) gives the regrid; two Basic grids of different level counts are incompatible; a model grid, or a side with no grid, is unsupported (the graph cannot bind a model grid's PLE/ZLE field as a Transform input). A Basic grid names no physical dimension, so against a fixed or model grid of another level count there is no common dimension and `build_transform` fails (`_FAIL`, nonzero rc), which `ExtensionResolution` still reports unsupported (it treats a nonzero rc from `build_transform` as unsupported). `build_transform_for_item` makes an item class other than FIELD and VECTOR (a BRACKET becomes a Field before the vertical step; FIELDBUNDLE, VECTORBRACKET, SERVICE, STATE and WILDCARD are unsupported), and a non-`CENTER` stagger unsupported at connect, when the pair holds both grids; the stagger and holds-both guards apply to a VECTOR as to a Field; a tip with no `ITEM_SHAPE` entry is not restricted. `covered_kinds` adds `VERTICAL_ORIENTATION`. Other overlaps `_FAIL` with distinct messages (no overlap, or more than one)

#### `VerticalStagger`

Kind constant: `VERTICAL_STAGGER_…`

Unsupported — mismatch is detected, repair is a stub: no Transform moves data between level centers and edges (`stagger_build_transform`). A stagger-only mismatch stays unsupported, and a vertical-grid step needs `CENTER` on the tip

#### `VerticalOrientation`

Kind constant: `VERTICAL_ORIENTATION_…`

Real: `VerticalFlipTransform` for a Field or, member by member, a VECTOR bundle (`orientation_build_transform`); `orientation_build_transform_for_item` makes an item class other than FIELD and VECTOR unsupported, and a tip with no `ITEM_SHAPE` entry is not restricted. When the vertical grids also mismatch, the vertical-grid step covers the orientation and no flip step is built. A Basic grid has no direction (`VerticalGrid%carries_direction()` is false for `BasicVerticalGrid`, which stores DOWN only as a placeholder), so an entry on a Basic grid is directionless (private `directionless` flag, `is_directionless()`): `needs_extension_for` is false when either side is directionless, no flip step is built, and the data are copied in the export's level order. `match_warning` logs a connect-time warning only when a Basic side has an explicit alignment opposite to the partner's real direction; a Basic side with no alignment holds `UNSPECIFIED` and never warns. An explicit `vertical_alignment` on a Basic item is still stored and written to the Field but never flips. `descriptor_resolve_deferred` also reaches `SPECIFIED` entries, so an explicit alignment learns that the component grid is Basic (`resolve_deferred`); an entry built from the item's own grid (private `grid_known` flag) is not overwritten. A grid with no direction (a single level) leaves the entry `SPECIFIED` holding `UNSPECIFIED`; `write_info` writes nothing for it, so the Field keeps `with_grid` (`orientation_write_info`). An `INVALID` direction still fails `write_info`. `UNSPECIFIED` against an explicit up or down still compares unequal. `FixedLevelsVerticalGrid%derive_direction` sets a fixed-levels grid's direction from its levels and `physical_dimension` (exact, case-sensitive): `height` and `altitude` increasing = UP, decreasing = DOWN; `pressure`, `depth`, `layer`, any other name or an unset dimension: increasing = DOWN, decreasing = UP; one level is `UNSPECIFIED`; non-monotonic levels fail. `MirrorVerticalGrid` is DOWN (the default in `VerticalGrid.F90`) and `BasicVerticalGrid` stores that DOWN but carries no direction (see above); `ModelVerticalGrid` is DOWN unless its YAML `direction:` is set. So by default a fixed height grid (UP) and a model height grid (DOWN) differ in direction

#### `HorizontalDimsSpec`

Kind constant: `HORIZONTAL_DIMS_SPEC_…`

Incompatible — GEOM vs NONE is detected in both directions and can never connect

#### `Attributes`, `UngriddedDims`, `Conservation`, `Normalization`

Kind constant: `…_CHARACTERISTIC_KIND`

Incompatible — legacy rejects every mismatch of two non-mirror values, so a detected mismatch can never connect

#### `UngriddedDims` (read-back)

Kind constant: `UNGRIDDED_DIMS_…`

Overrides `harvest`, `wants_harvest` and `resolve_deferred`. Only a `DELEGATED` (provider-waiting) entry—created by the explicit `DEFERRED_UNGRIDDED_DIMS` marker—takes the dims a provider recorded on its Field or FieldBundle Info (including recorded empty dims; `CharacteristicDefaults` has/get/set `ungridded_dims`). A `SPECIFIED` entry keeps its declaration and records a mismatch if the provider disagrees, and a `MIRRORED` entry takes nothing. Legacy's `update_from_payload` conflict (declared one value, provider another; the payload wins) is therefore not reproduced: the declared value wins. TypeKind has its own read-back, above.

#### `QuantityType`

Kind constant: `QUANTITY_TYPE_CHARACTERISTIC_KIND`

Incompatible for a quantity-type mismatch; unsupported when only the basis differs (both real bases; `BASIS_NONE` is a basis wildcard, `QUANTITY_UNKNOWN` is not a wildcard): a conversion is possible but not built. Factory status by intent: declared -> `SPECIFIED`; undeclared (or declared `QUANTITY_UNKNOWN`) -> `DEFERRED` on EXPORT/INTERNAL, `UNCHECKED` on IMPORT. `is_deferred_fatal` is `quantity_type_required()` (`ValidationPolicy.F90`, key `field_dictionary: require_quantity_type`, no legacy counterpart; strict validation alone does not set it). An unsupplied one falls back to `UNCHECKED` with one summary warning

#### `Expression`

Kind constant: `EXPRESSION_CHARACTERISTIC_KIND`

Never compared; the declared expression string (`ValueCharacteristic`, no Info key); `build_transform` is the unsupported stub. Only EXPRESSION items carry it. The `UngriddedDims`, `Attributes`, `QuantityType`, `Conservation`, `Normalization` and `RestartMode` factories also give an EXPRESSION item an entry (via `has_field_metadata` / `carries_field_description`), so an EXPRESSION export with ungridded dims against a FIELD import is a connection conflict

#### `StandardName`

Kind constant: `STANDARD_NAME_…`

By validation mode (`ValidationPolicy.F90`, design A25): strict, incompatible; permissive (default), a match with a connection warning (`match_warning`), the export's name wins. FIELD and BRACKET carry it

#### `LongName`

Kind constant: `LONG_NAME_…`

Never compared (`needs_extension_for` is always false); `build_transform` is the unsupported stub

#### `RestartMode`

Kind constant: `RESTART_MODE_…`

Never compared; `build_transform` is the unsupported stub. FIELD only; per-alias
