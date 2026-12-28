# Verification log

Part of skill `graph-architecture`. Verbatim from the head of the old `docs/graph/ARCHITECTURE.md`
(the "Verified" block); "§" numbers here are the OLD section numbers, which the headings in `references/` and `SKILL.md` keep.
"Below" means the text of this skill. Mapping of old sections to new files: the table in `docs/graph/ARCHITECTURE.md`.

Facts below were verified against the tree on 2026-10-21 unless marked
**[ASSUMPTION]**; updated 2026-11-11 through `002164e39` (§1.1-§1.2,
§2.2-§2.4, §2.6, §2.7, §3, §4). Re-verified on 2026-11-11 against the
source in this pass: the VerticalOrientation row and the
DEFERRED-resolution paragraph in §1.1, and the Basic-grid statement in the
vertical-regridding limitation in §3, all against
`VerticalOrientationCharacteristic.F90`, `StateItemDescriptor.F90`,
`VerticalColumnRegridTransform.F90` and `make_characteristics.F90`.
Bundle-geom ownership (`UnownedGeom.F90`, harvest, `BundleMemberSupport.F90`,
`HorizontalBundleRegridTransform.F90`) verified against the source on
2026-11-21. Re-verified on 2026-12-02 against `0c588703d`, branch
`feature/#5286-graph-phase-6`: the bundle-geom ownership paragraph above,
the shared-helper rows of §1.1 and §1.2 (`ItemClassPredicates.F90`,
`StateItemNodeWalk.F90`, `GraphExport.F90`'s `collect_graph`,
`wire_geometry`, `ensure_export_payload`, `collect_spec_entries`,
`insert_alias`) and the item-class and aliasing text of §2.6 and §2.7.
Re-verified on 2026-12-02 against `beef4e1ee`: the `HierarchyGraph`,
`HierarchyRegistry` and `ComponentGraph` rows of §1.1 and the forward-network,
`add_dependency` and freeze text of §2.2.
Re-verified on 2026-12-02 against `40d3b86bf`: the provider read-back text
(`wants_harvest`, the Geometry and UngriddedDims rows, the DEFERRED-fill and
harvest paragraphs of §1.1, the ordering paragraph of §2.4), the scenario
list and count of §1.2, and the limitations of §3 (against
`GeometryCharacteristic.F90`, `UngriddedDimsCharacteristic.F90`,
`StateItemCharacteristic.F90`, `StateItemDescriptor.F90`,
`GraphBuilder_Geometry_smod.F90`, `ExtensionResolution.F90`,
`EsmfRegridder.F90` and `Test_Scenarios.pf`).
Updated on 2026-12-15 for the temporary SERVICE support (`C2-service-exports`,
branch `feature/wdboggs/#5597_retirable_service_port` at `998e7027d`): the
SERVICE rows of `graphbuilder-integration.md` (§1.2 submodule table, §2.6,
§2.7), the `initialize_accept_transfer.F90` row and the bundle paragraph of
§2.4 (`lifecycle-and-ports.md`), the payload sentence in
`extension-chains-and-materialization.md` and the SERVICE bullets of §3,
against `GraphBuilder_ServicePort_smod.F90` and its hooks.

Reference split (information architecture only; no facts re-verified, no source read): the former
`characteristics-and-transforms.md` text was moved unchanged into `build-transform-coverage.md`,
`characteristic-details.md`, `characteristic-status-and-harvest.md`,
`extension-chains-and-materialization.md`, `expression-items.md` and `transforms-implementation.md`;
the old filename is now an index. Wherever the stamps above name "the Geometry and UngriddedDims rows",
"the VerticalOrientation row", the "DEFERRED-resolution paragraph", "the DEFERRED-fill and harvest
paragraphs" or "the bundle-geom ownership paragraph" (status file; the member code is in `transforms-implementation.md`) of §1.1, read them as the sections of
`characteristic-details.md` / `characteristic-status-and-harvest.md`; "the shared-helper rows of §1.1"
(`ItemClassPredicates.F90`, `StateItemNodeWalk.F90`, `GraphExport.F90`) are in `module-table.md`, the §1.2 helpers
(`wire_geometry`, `ensure_export_payload`, `collect_spec_entries`, `insert_alias`) are in
`graphbuilder-integration.md`, and only the `BundleMemberSupport.F90` text is in `transforms-implementation.md`. The coverage table in
`build-transform-coverage.md` condenses the former table's third column; the full cells are in
`characteristic-details.md`.
- 2026-12-28: callback copy path (`CallbackMemberBridge`, `check_callback_members_compatible`, `GraphBuilder_CallbackExecution_smod.F90`) written against the working tree of branch `wt/5653-slice1-units`; module-table, graphbuilder-integration and known-limitations updated.
