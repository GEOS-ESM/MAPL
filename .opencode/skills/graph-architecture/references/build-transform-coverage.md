# `build_transform` coverage by characteristic

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` section 1.1 "Characteristics" table, split from the former `characteristics-and-transforms.md` (now an index).
This file answers "which characteristics have a real `build_transform`, which are unsupported stubs". Conditions, exceptions and read-back rules per kind: `characteristic-details.md`. The concrete Transform classes: `transforms-implementation.md`.

Outcomes: **Real** = a `Transform` is built; **Unsupported** = `outcome = BUILD_TRANSFORM_UNSUPPORTED` (a stub, or a case the graph cannot repair yet); **Incompatible** = `outcome = BUILD_TRANSFORM_INCOMPATIBLE` (a pair that can never connect); **Never compared** = `needs_extension_for` is always false.

| Characteristic | Kind constant | `build_transform` today |
|---|---|---|
| `PhysicalUnits` | `PHYSICAL_UNITS_CHARACTERISTIC_KIND` | Real: `UnitsConverterTransform` (Field; VECTOR bundle member by member) |
| `TypeKind` | `TYPE_KIND_…` | Real: `TypeKindConverterTransform` (Field; VECTOR bundle member by member) |
| `ItemShape` | `ITEM_SHAPE_…` | Real only for `BRACKET`→`FIELD` (`BracketTimeInterpolationTransform`); `VECTORBRACKET`→`VECTOR` unsupported; pairs the shape matrix rejects are incompatible |
| `Geometry` | `GEOMETRY_…` | Real when both sides hold an `ESMF_Geom`: `HorizontalRegridTransform` (FIELD), `HorizontalBundleRegridTransform` (VECTOR, BRACKET); an id-only pair, and FIELDBUNDLE, VECTORBRACKET, SERVICE, STATE, WILDCARD are unsupported; both sides declaring a regridder param is incompatible |
| `VerticalGrid` | `VERTICAL_GRID_…` | Real: `VerticalColumnRegridTransform` (Field; VECTOR member by member) when both grids hold level values for the shared dimension; a model grid, a side with no grid, other item classes and a non-`CENTER` stagger are unsupported; two Basic grids of different level counts are incompatible |
| `VerticalStagger` | `VERTICAL_STAGGER_…` | Unsupported (mismatch detected, repair is a stub) |
| `VerticalOrientation` | `VERTICAL_ORIENTATION_…` | Real: `VerticalFlipTransform` (Field; VECTOR member by member); other item classes unsupported |
| `HorizontalDimsSpec` | `HORIZONTAL_DIMS_SPEC_…` | Incompatible |
| `Attributes`, `UngriddedDims`, `Conservation`, `Normalization` | `…_CHARACTERISTIC_KIND` | Incompatible |
| `QuantityType` | `QUANTITY_TYPE_CHARACTERISTIC_KIND` | Incompatible for a quantity-type mismatch; unsupported when only the basis differs |
| `Expression` | `EXPRESSION_CHARACTERISTIC_KIND` | Never compared; unsupported stub |
| `StandardName` | `STANDARD_NAME_…` | By validation mode: strict, incompatible; permissive (default), a match with a connection warning |
| `LongName` | `LONG_NAME_…` | Never compared; unsupported stub |
| `RestartMode` | `RESTART_MODE_…` | Never compared; unsupported stub |

"Unsupported" means `build_transform(this, goal, transformer, outcome, rc)`
sets `outcome = BUILD_TRANSFORM_UNSUPPORTED` (`BuildTransformOutcome.F90`)
with `rc = _SUCCESS` and raises nothing; `ExtensionResolution` then reports
the kind through `unsupported_characteristics`. A test of a stub-axis
mismatch asserts that outcome or entry and needs no
`@assertExceptionRaised`. A pair that can never connect sets
`outcome = BUILD_TRANSFORM_INCOMPATIBLE` instead (also `rc = _SUCCESS`,
raises nothing). `outcome` is `BUILD_TRANSFORM_OK` when a Transform was
built. `rc` is nonzero only for a genuine failure.
`ExtensionResolution` returns it through the optional `conflict` argument
(kind plus both `get_signature()` values); `graphbuilder_resolve_connections`
collects it in `connection_conflicts` and the connect hook logs it as a
"connection conflict" warning, apart from the "no registered extension
provider" one. Status conflicts still go to `unsupported_characteristics`.
Any other nonzero rc is a genuine error.
