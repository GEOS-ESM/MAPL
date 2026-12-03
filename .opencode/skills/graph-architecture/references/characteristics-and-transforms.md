# Characteristics and Transforms (graph core): index

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
This file holds no facts. It was split by topic so a task loads only the part it needs;
the old `docs/graph/ARCHITECTURE.md` section 1.1 "Characteristics" and "Transforms" parts now live here:

| Old content | File |
|---|---|
| The `build_transform` table (one line per kind) and what "unsupported" / "incompatible" mean | `build-transform-coverage.md` |
| Per-kind rules: the full text of each table row (Geometry, VerticalGrid, VerticalOrientation, UngriddedDims read-back, QuantityType, Expression, StandardName, ...) | `characteristic-details.md` |
| `CharacteristicStatus`, status resolution, `DEFERRED` fill, harvest, `wants_harvest`, Info writes, factories, `SetSharedCharacteristic` | `characteristic-status-and-harvest.md` |
| `covered_kinds`, `build_chain`, `materialize_field_extension`, bundle extensions, `advertise_one`, extension chain node descriptors | `extension-chains-and-materialization.md` |
| Expression items, `ExpressionTransform` resolution, adopted kinds | `expression-items.md` |
| The concrete Transforms (`graph/transforms/`), bundle member support, vertical regrid | `transforms-implementation.md` |
| Adding or converting a characteristic | `docs/graph/adding-a-characteristic.md` |
