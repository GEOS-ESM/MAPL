# Module table (graph core, `superstructure/generic/graph/`)

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` sections: 1, 1.1 (intro and file table). Headings keep the old section numbers.

## 1. Module map (`superstructure/generic/`)

### 1.1 Graph-neutral core (`superstructure/generic/graph/`)

No dependency on `OuterComponent`/`StateRegistry` (REQ-CG-002). Layout:
files at the top level, and subdirectories `characteristics/`,
`transforms/`, `callback/`, `id_types/` (plus `IdTemplate.inc`),
`containers/` (gFTL instantiations); tests: see `references/build-and-test.md`.

| File | Responsibility |
|---|---|
| `id_types/NodeId.F90`, `DependencyNetworkId.F90`, `PortId.F90`, `HierarchyId.F90`, `CallbackInterfaceId.F90` | Identity types generated from `id_types/IdTemplate.inc` |
| `HierarchyGraph.F90`, `HierarchyGraph_DemandDrivenUpdate.F90` | Hierarchy-wide `NodeId→GraphNode` and `DependencyNetworkId→DependencyNetwork` maps plus the shared id generators. Also owns the hierarchy's one forward network (created in `initialize`), the transform `PortBindingTable`, and the reuse index (`add_reuse_entry`/`get_reuse_entry`; keys `EXTCHAIN:`, `EXPREVAL:`, `CALLBACK_COLLECTION:`, `WILDCARD_COLLECTION:`). Owns the hierarchy-wide graph operations: `add_dependency` with the one-producer rule (`forward_producer_conflict`), `bind_port` validation, `validate_network` (with the private `classify_nodes`), `freeze_forward_network`, and the demand-driven `update(node_id, unusable, network_id, rc)` (the submodule file; default the forward network) |
| `HierarchyResources.F90`, `HierarchyRegistry.F90` | Container for one `HierarchyGraph`; process-wide registry keyed by `HierarchyId` (`request_new_hierarchy`, `get_hierarchy_resources`, `release_hierarchy`). A pointer from `get_hierarchy_resources` is valid within one routine and is never stored in a module variable or a component; the backing gFTL map keeps entry addresses stable until that entry is erased, so inserting or releasing other hierarchies does not invalidate it, and `release_hierarchy` leaves only pointers into the released entry stale |
| `GraphNode.F90`, `BaseGraphNode.F90`, `StateItemNode.F90`, `OperationGraphNode.F90`, `MethodGraphNode.F90` | Node hierarchy. `StateItemNode%has_short_name()` is false for a nameless node (extension, expression result); `get_short_name()` then returns `''`. |
| `GraphStateItem.F90` | Payload of a `StateItemNode`: Field/FieldBundle/State handle (at most one allocated) and the member maps. The variant tag is read and written only through `MAPL_FieldGet/Set(state_item_variant=)`, `MAPL_FieldBundleGet/Set(state_item_variant=)` and `MAPL_StateGet/Set(state_item_variant=)`; `MAPL_StateItem_Flag` lives in `enums/StateItemFlag.F90` and its Info key in `infrastructure/field/StateItemVariantInfo.F90` and `utils/MAPL_ESMF_InfoKeys.F90`. |
| `StateItemDescriptor.F90` | Description of a state item, owned by `StateItemNode` (`get_descriptor()` returns a pointer): the characteristics map (`has/get/set_characteristic`, `get_characteristics`) plus the `declared_*` values, and the (item type, kind) mirrored-export allowlist. Independent of any ESMF handle. |
| `DependencyNetwork.F90` | Acyclic adjacency-list storage |
| `ComponentGraph.F90` | Per-`OuterComponent` owner of resource index, import/export port tables, its own write-back networks, lifecycle state. Its `add_dependency`, `bind_port`, `validate`, `freeze_forward_network`, `forward_producer_conflict` and `update(node_id, unusable, network_id, rc)` are forwarders: each checks this graph's own lifecycle (finalized, frozen) and, except `update`, which write-back networks it owns, then calls the `HierarchyGraph` routine of the same name with `rc` passed straight through (`update` checks only the finalized state, not network ownership). It has no network of its own for forward edges: `get_forward_network_id` returns the hierarchy's. Node/network storage is in `HierarchyGraph`, reached via a stored `HierarchyId`. |
| `NodeRevision.F90`, `NodeLabel.F90` | Revision stamps; visualization labels |
| `PortSpec.F90`, `PortBindingKey.F90`, `PortBindingTable.F90`, `ArgumentSpec.F90`, `AccessSpec.F90` | Transform port declarations and external port-binding table; method argument specs |
| `ExtensionResolution.F90` | Mismatch detection (`find_mismatched_characteristics`), extension-chain build (`find_or_build_extension_chain`), reuse lookup. Optional `private_chain` skips the reuse index both ways; optional `target_node_id` ends the chain on an existing item (implies private) |
| `ExtensionMaterialization.F90`, `CompositeStateMaterialization.F90`, `GeomProxyField.F90` | Real ESMF object creation for extension nodes, composite members, geometry nodes |
| `MethodInvocation*.F90`, `GridCompMethodInvocation.F90`, `StateMethodInvocation.F90`, `GridCompDriverPhaseInvoker.F90` | Method invocation layer |
| `callback/*` | Callback interface/method/state-binding data model and registry |
| `GraphExport.F90` | Graph-neutral DOT/JSON topology export. `export_graph_dot` and `export_graph_json` format the same records: the private `collect_graph` walks the graph once into `ExportNode`/`ExportEdge` arrays (nodes in `NodeIdSet` order, including ids a network references but the graph does not own; edges network by network, then source node, then successor), so the two outputs always hold the same nodes, edges and revision/label choices |
| `StateItemNodeWalk.F90` | `for_each_state_item_node(graph, op, rc)` (`mapl_StateItemNodeWalk_mod`): calls `op` on each `StateItemNode` among `graph%get_node_ids()` (that graph's own nodes only, in `NodeIdSet` order), skipping an id with no node or a node of another class; a failing `op` stops the walk |
| `ItemClassPredicates.F90` | `is_graph_creatable_class(item_class)` (`mapl_ItemClassPredicates_mod`): true for FIELD, VECTOR and BRACKET, the item classes the graph creates a payload for (SERVICE, STATE and the rest are outside the set). Not `pure`: ESMF's `==` on `ESMF_StateItem_Flag` is not |
| `UnownedGeom.F90` | `get_unowned_geom(geom, unowned, rc)`: for a geom read from an `ESMF_FieldBundle` (the bundle's own wrapper, freed by ESMF when the bundle goes empty), the `GeomManager` geom with the same MAPL geom id and an equal grid (`ESMF_GridMatch` EXACT or better, since ids minted outside the manager can coincide), else a new wrapper of the grid or mesh. Used wherever the graph keeps a bundle's geom: harvest, `ensure_output_members`, `HorizontalBundleRegridTransform`'s cached regridder geoms |
| `GraphOwnsUserStates.F90` | Switch `set_graph_owns_user_states` (off by default); `graph_populates_user_states()` is the switch AND `GRAPH` mode, and every gate asks that, never the bare switch |
| `GraphMode.F90` | `registry` / `graph` / `both` selector (`mapl_GraphMode_mod`) |
| `StringSortUtilities.F90` | Shared `sorted_names` helper |

The `characteristics/` and `transforms/` subdirectories are described in `references/build-transform-coverage.md` (coverage), `references/characteristic-details.md`, `references/characteristic-status-and-harvest.md`, `references/extension-chains-and-materialization.md`, `references/expression-items.md` and `references/transforms-implementation.md` (index: `references/characteristics-and-transforms.md`);
the integration layer (`GraphBuilder*.F90`) in `references/graphbuilder-integration.md`.
