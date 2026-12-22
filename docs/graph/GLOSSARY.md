# Glossary: legacy layer to graph layer

The legacy component-hierarchy/coupler layer (`superstructure/generic/`
outside `graph/`: `specs/`, `registry/`, `connection/`, `transforms/`)
and the graph-native layer (`superstructure/generic/graph/` plus
`GraphBuilder*.F90`) solve the same problem with different vocabulary.
This table maps one to the other. "Parallel" means a code-independent
reimplementation, not a wrapper: graph code must not call the legacy
item (`docs/graph/CONVENTIONS.md` §3).

The planned end state replaces the legacy column; nothing in it is
deprecated yet.

## Core mapping

| Legacy (`specs/`, `registry/`, `connection/`, `transforms/`) | Graph layer | Notes |
|---|---|---|
| `StateItemAspect` | `StateItemCharacteristic` (`ValueCharacteristic`, `ReferenceCharacteristic`) | One metadata axis of an item. Legacy compatibility is `can_connect_to`/`matches`/`make_transform`; graph is `needs_extension_for`/`build_transform`. |
| `AspectStatus` (`ASPECT_STATUS_INVALID`, `FROM_COMP`, `SPECIFIED`, `MIRRORED`, `DEFERRED`, `UNCHECKED`) | `CharacteristicStatus` (`INVALID`, `SPECIFIED`, `MIRRORED`, `UNCHECKED`, `DEFERRED`) | Graph has no `FROM_COMP`. The plan collapses it into `SPECIFIED` (plan D2). |
| `AspectId` | `StateItemCharacteristicKind` | Map key identifying the axis. |
| `AspectMap` (inside `StateItemSpec`) | `StateItemCharacteristicMap` (inside `StateItemDescriptor`) | The map lives in the descriptor owned by `StateItemNode`. |
| `ClassAspect` (`FieldClassAspect`, `BracketClassAspect`, `ExpressionClassAspect`, `WildcardClassAspect`, …) | `ItemShapeCharacteristic` | Structural class of an item. Every shape carries one. Graph converts Bracket→Field only through the characteristic; Expression and Wildcard are resolved by dedicated `GraphBuilder` code. |
| `ClassAspect%get_aspect_order(goal_aspects)` | `ItemShapeCharacteristic%get_extension_order(goal, rc)` | Per-shape lists from legacy; applied by `resolve_characteristics`. Kinds a list omits follow by kind name. |
| `UnitsAspect` | `PhysicalUnitsCharacteristic` | |
| `TypekindAspect` | `TypeKindCharacteristic` | |
| `GeomAspect` | `GeometryCharacteristic` | Geometry is also a graph node (`GeomProxyField`). |
| `VerticalGridAspect` | `VerticalGridCharacteristic` (grid), `VerticalStaggerCharacteristic`, `VerticalOrientationCharacteristic` | Legacy keeps grid, stagger and alignment in one aspect; the graph splits them into three characteristics. `VerticalGridCharacteristic%needs_extension_for` follows `VerticalGridAspect%typesafe_matches` for the grid (same id, or `matches()`, so a Basic grid matches a grid with the same level count); legacy then compares the resolved alignment in the same aspect, the graph compares orientation as its own kind and exempts a Basic grid (it has no direction, so such a pair builds no orientation step; legacy errors at connect for a Basic pair whose alignments differ). |
| `UngriddedDimsAspect`, `StandardNameAspect`, `AttributesAspect`, `QuantityTypeAspect`, `ConservationAspect`, `NormalizationAspect` | `UngriddedDimsCharacteristic`, `StandardNameCharacteristic`, `AttributesCharacteristic`, `QuantityTypeCharacteristic`, `ConservationCharacteristic`, `NormalizationCharacteristic` | Same names minus `Aspect`. Mismatch detection works; `build_transform` reports incompatible, except `StandardName`, whose mismatch is a match with a warning in permissive `ValidationMode` and incompatible in strict mode (see `.opencode/skills/graph-architecture/references/characteristics-and-transforms.md`), and `QuantityType`'s basis-only mismatch (same quantity type, two real bases), which reports unsupported because a conversion can exist. |
| `StateItemSpec` | `StateItemNode` + `StateItemDescriptor` + `GraphStateItem` | Spec = description + producer/consumer. Graph = node (identity, revision) + descriptor (description) + payload (ESMF handle); producer/consumer are dependency edges. |
| `VariableSpec` | `VariableSpec` (unchanged) | Fortran-level user declaration. Graph reads it in `advertise_one`; `VariableSpec%make_characteristics` fills the characteristics map beside the legacy `make_aspects`. |
| `ExtensionTransform` (`ConvertUnitsTransform`, `CopyTransform`, `RegridTransform`, `VerticalRegridTransform`, `TimeInterpolateTransform`, `NormalizationTransform`, `EvalTransform`) | `Transform` / `TransformGraphNode` (`UnitsConverterTransform`, `TypeKindConverterTransform`, `BracketTimeInterpolationTransform`, `ExpressionTransform`, `HorizontalRegridTransform`, `HorizontalBundleRegridTransform`, `VerticalColumnRegridTransform`, `VerticalFlipTransform`) | Graph transforms compute over named ports. `HorizontalRegridTransform` duplicates `RegridTransform` for Fields and `HorizontalBundleRegridTransform` does so for VECTOR and BRACKET bundles; `GeometryCharacteristic%build_transform_for_item` builds them when both sides hold a geom (FIELDBUNDLE, VECTORBRACKET, SERVICE, STATE and WILDCARD are not regridded in the graph; the chain links of a VECTOR or BRACKET are memberless bundles whose members the Transforms create at compute). `VerticalColumnRegridTransform` (R4 and R8, linear only) and `VerticalFlipTransform` split what legacy `VerticalRegridTransform` does in one class (the column regrid, which also covers an orientation change between the two grids, and the array reversal when the grids match and only the alignment differs). `VerticalGridCharacteristic%build_transform` builds the first for a Field or a VECTOR bundle when both grids hold level values for their shared dimension, and `VerticalOrientationCharacteristic%build_transform` the second (both for a Field or a VECTOR; a BRACKET is a Field before the vertical step); legacy regrids a model grid through its PLE/ZLE coordinate field, which the graph does not (unsupported at connect), and the graph vertically regrids only a Field or a VECTOR; FIELDBUNDLE, VECTORBRACKET, SERVICE, STATE and WILDCARD are unsupported (`.opencode/skills/graph-architecture/references/characteristics-and-transforms.md`). |
| `CouplerMetaComponent`, `GenericCoupler` (gridcomp wrapping a transform) | `TransformGraphNode` node in the dependency graph | |
| `StateRegistry` | `ComponentGraph` (per component) over `HierarchyGraph` (hierarchy-wide storage) | Legacy registry also builds the real `ESMF_State`; graph does it in `GraphBuilder_StatePopulation_smod.F90` (`graph` mode only). |
| `VirtualConnectionPt` | `NodeId` (item) and `PortId` (named port) | Legacy keys by declared name; graph keys by opaque, hierarchy-wide id. Declared names still match connections via `VirtualConnectionPt%matches()`. |
| `ActualConnectionPt` | `NodeId` of the resolved node | |
| `ExtensionFamily` (primary + derived specs per virtual pt) | `ExtensionResolution` (`find_mismatched_characteristics`, `find_or_build_extension_chain`) and extension `StateItemNode`s | Chain of extension nodes replaces the family set. |
| `StateRegistry%propagate_unsatisfied_imports` / `propagate_exports` | `graphbuilder_run_propagate_hook` / `graphbuilder_run_export_propagate_hook` | Run in sequence with the legacy calls in `initialize_advertise.F90`. |
| `Connection`, `SimpleConnection`, `MatchConnection`, `ReexportConnection` | Same types (shared) | Graph resolution dispatches on `SimpleConnection` and `MatchConnection`; `ReexportConnection` is handled by `run_reexport_hook`, which adds an export port. These are in the integration seam, not duplicated. |
| `ExpressionClassAspect` + `EvalTransform` | Expression placeholder + `graphbuilder_run_expression_hook` (names check) + per-consumer `ExpressionTransform` evaluation | N:1, not pairwise; one evaluation per consumer, built in `resolve_one_pair`. `ExpressionCharacteristic` holds the declared expression string. |
| `WildcardClassAspect` | `resolve_wildcard_destination` | Each match is a composite member of the import. |
| `ServiceClassAspect` | callbacks (`graph/callback/`) | Service is being retired in favor of callbacks. Until then the graph has temporary, limited SERVICE support (`GraphBuilder_ServicePort_smod.F90`, #5645), not a full migration. |
| `GRAPH_MODE_*` | `mapl_GraphMode_mod` | `registry` (default, legacy only), `both`, `graph`. Production switch: `mapl: graph_mode: registry|both|graph` in the framework configuration (`GraphModeConfig.F90`); tests call `set_graph_mode()`. |

## Graph-only terms

| Term | Meaning |
|---|---|
| Advertise | `advertise_one` creates a `StateItemNode` from a `VariableSpec`. |
| Activate / connect | Connection resolution (`run_activate_hook`) and post-freeze convergence (`run_connect_hook`, `run_graph_freeze_hook`). |
| Mirrored import | An import bubbled up from a child into the parent's import-port table (not the resource index). |
| Propagated export | A child's export in the parent's export-port table, named `child/short_name`. |
| Re-export port | A graph export port created by `run_reexport_hook`, named by the re-export destination and bound to the source's existing node (own internal or descendant export). Legacy: `ReexportConnection`. |
| Export port walk | `populate_export_ports` in `graphbuilder_populate_state`: aliases each export port's bound-node Field into the user export state under the port name (switch on, `GRAPH` mode). Legacy: the `add_to_states` primary pass in `user` mode, which skips child-owned names (non-empty `comp_name`); the graph's user passes skip a propagated name (slash) the same way (`include_propagated` false), and the outer pass (`graphbuilder_populate_outer_state`) writes it to the outer export state only. |
| `CREATED` / `ALLOCATED` / `ACTIVE` | `allocation_status` values on a node's Field or, for a VECTOR or BRACKET, FieldBundle: `CREATED` = empty Field (or memberless bundle) made at advertise (legacy `FieldClassAspect%create` / the bundle class aspects' `create`, called from `advertise_variable`); `ACTIVE` = legacy `activate` (`FieldClassAspect`); `ALLOCATED` = completed and allocated (legacy `allocate_items` allocates, but never writes this status key). A graph-created Field or bundle is `CREATED` and an original (alias id 0); a legacy item aliased over it replaces and destroys it. |
| Bundle creation | `advertise_one` makes an empty `CREATED` `FieldBundle` for every VECTOR item and every BRACKET export (`create_bundle_extension`); a connection that consumes it completes it in place (members named for the components, or `bracket_size` members). Legacy: `VectorClassAspect%create` / `BracketClassAspect%create` at advertise and `allocate` for the members; a legacy bundle aliased over the created one replaces it. Temporary support for SERVICE in graphs (`GraphBuilder_ServicePort_smod.F90`) gives every SERVICE item its own empty `ACTIVE` SERVICE bundle at advertise, outside registry mode; it will be eliminated once all components use the callback mechanism. |
| Resource index | Per-`ComponentGraph` map of directly advertised items. |
| Forward network | The hierarchy's one `DependencyNetwork`, owned by `HierarchyGraph`: every edge that carries data toward a consumer, whichever component declared it. A pull (`ComponentGraph%update`, which forwards to `HierarchyGraph%update`) follows only this network. `HierarchyGraph` also checks the one-producer rule on `add_dependency` and validates and freezes it. No legacy term. |
| Write-back network | A `DependencyNetwork` a `ComponentGraph` creates for the return edge of an inout borrower (a callback no longer has one: the Invoker works on the Handler's State in place). Never pulled. No legacy term. |
| Reuse index | `HierarchyGraph` map from a semantic key (`EXTCHAIN:`, `EXPREVAL:`, `CALLBACK_COLLECTION:`, `WILDCARD_COLLECTION:`) to the nodes already built, so a chain or evaluation is shared across components. No legacy term. |
| Extension | A framework-created `StateItemNode` plus `TransformGraphNode` inserted between a mismatched export and import. |
| Variant | `MAPL_StateItem_Flag` tag refining an ESMF kind (`GEOM`, …) in ESMF Info. |
| Unowned geom | An `ESMF_Geom` the graph may keep without it being freed under it. ESMF frees the private geom wrapper of an `ESMF_FieldBundle` when the bundle's members are removed, so a geom read back from a bundle is replaced by `get_unowned_geom` (`graph/UnownedGeom.F90`): the `GeomManager` factory geom with the same MAPL geom id and an equal grid, else a new wrapper of the same grid or mesh. No legacy term. |
| Graph-creatable class | An item class the graph creates a payload for: FIELD, VECTOR or BRACKET (`is_graph_creatable_class`, `graph/ItemClassPredicates.F90`). SERVICE (limited, retirable port), STATE (opaque pass-through, issue #5613) and the rest are not. No legacy term. |
| Frozen | After `freeze()` a `ComponentGraph` accepts no new nodes or edges. |
| Composite state / member | A `STATE`-typed item with named members; members have no ports of their own. |
| Expression placeholder | An EXPRESSION export: no edges, never materialized; each consumer gets its own evaluation (result node + `ExpressionTransform`). Legacy: `ExpressionClassAspect` item. |
| Consumer-adopted kinds | Kinds in the (item type, kind) mirrored-export allowlist (`get_consumer_adopted_kinds`): the evaluation result takes the consumer's value for them. No legacy term. |
| `declared_wins` | Allowlist flag: a `SPECIFIED` value declared on the expression beats the consumer's. False only for TYPE_KIND (precision is always the consumer's). No legacy term. |
| Deferred fallback | A `DEFERRED` characteristic nothing supplied (and not fatal, e.g. QuantityType) becomes `UNCHECKED` at connect, with one summary warning. No legacy term. |
| Tip | The characteristic map after an extension-chain step; the extension node's descriptor. |
| `covered_kinds(tip, goal)` | Kinds one repair step settles (default: its own kind; only kinds in both maps). |
| Incomplete kind | A characteristic whose `is_complete()` is false; reported as `incomplete_characteristic:<KIND>` by `check_materializable`. |
| `harvest` | `StateItemCharacteristic%harvest(handle, defaults)`: fill a characteristic from a realized field (`VerticalStagger`, `QuantityType`, and the values a provider records on its export: `Geometry`'s regridder param, `UngriddedDims`). Legacy: `StateItemAspect%update_from_payload`. |
| `wants_harvest` | `StateItemCharacteristic%wants_harvest()` (default false; `StateItemDescriptor%wants_harvest()` is true when any characteristic's is): a settled, complete entry may still take a value the component recorded, so `graphbuilder_harvest_deferred` visits the node although nothing is unresolved or incomplete. `Geometry` is true while a compared entry holds no regridder param, `UngriddedDims` while a `SPECIFIED` entry holds no dims. No legacy term. |
| Characteristic status `UNCHECKED` | "Always match, user beware." |
