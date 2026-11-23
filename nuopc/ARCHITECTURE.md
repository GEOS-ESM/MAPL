# MAPL under NUOPC: the generic NUOPC model

**Audience:** coding agents and developers running MAPL components in a NUOPC application.
**Describes:** the MAPL3 line, branch `feature/#5255-generic-nuopc`.
**Verified against:** `MAPL` @ `1f3a7f1d` plus the uncommitted cap rewrite (2026-11-23).

Up: [repository architecture](../docs/ARCHITECTURE.md), [AGENTS.md](../AGENTS.md).
Compare: the MAPL executable driver, [gridcomps/cap](../gridcomps/cap/ARCHITECTURE.md).

## 1. Purpose

`nuopc/` (library `MAPL.nuopc`) lets a NUOPC driver run a MAPL component as a
`NUOPC_Model`. A NUOPC application adds it with
`NUOPC_DriverAddComp(driver, "OCN", SetServices, hconfig=...)`, where
`SetServices` is `mapl_GenericNuopcModel_mod`'s and the hconfig is the MAPL
component's configuration (`mapl:` section, user `setServices`, children).

## 2. Design: a NUOPC cap

`GenericNuopcModel.F90` is a cap, like `mapl/CapDriver.F90`, not a MAPL meta
type:

- `SetServices` calls `NUOPC_CompDerive`, creates an ordinary generic MAPL
  component with `mapl_GridCompCreate(name, config=hconfig)` and
  `mapl_GenericSetServices`, and stores its `MAPL_GriddedComponentDriver` in
  private state (label `MAPL::NuopcCap::private`). The MAPL component has the
  NUOPC model's name: outer `[OCN]`, user `OCN`.
- The NUOPC model is not a generic GridComp and holds no `OuterMetaComponent`.
  The MAPL root is `[OCN]`: it owns the hierarchy, and graph freeze runs there.
- The specializations drive the MAPL component with MAPL phase indices through
  the driver, using only public interfaces (`mapl_generic_api`,
  `mapl_component_api`, `mapl_enums_api`). The generic layer has no NUOPC code.

## 3. Phase schedule

| NUOPC label | MAPL work |
|---|---|
| `label_Advertise` | `INIT_ADVERTISE`; advertise the boundary (section 4) |
| `label_ModifyAdvertised` | `INIT_MODIFY_ADVERTISED` |
| `label_RealizeProvided` | `INIT_GEOM_A`, `INIT_GEOM_B`, geometry check, `INIT_REALIZE_PROVIDED`, `INIT_ACCEPT_TRANSFER`, `INIT_REALIZE_ACCEPTED` (twice, as in `GENERIC_INIT_PHASE_SEQUENCE`), `INIT_GRAPH_FREEZE`; realize the boundary |
| `label_SetClock` | copy the model clock into the driver; `INIT_SET_CLOCK` |
| `label_DataInitialize` | `INIT_READ_RESTART`, copy boundary imports, `INIT_USER`; timestamp exports; `InitializeDataComplete` |
| `label_CheckImport` | imports must be at the model clock's current time |
| `label_Advance` | copy boundary imports to child imports (section 4); `RUN_USER`, `RUN_CLOCK_ADVANCE`, driver `clock_advance` (as `CapDriver`); NUOPC advances the model clock |
| `label_Finalize` | driver `finalize` |

Two deviations from `GENERIC_INIT_PHASE_SEQUENCE`, both forced by NUOPC:

- **The clock comes late.** NUOPC sets a model's internal clock at `IPDvXp07`
  (SetClock), after RealizeAccepted, and a specialization cannot see the clock
  the driver passes to earlier phases. So `INIT_SET_CLOCK` runs last before
  DataInitialize. MAPL's own init phases up to `INIT_GRAPH_FREEZE` do not read
  the clock, and ESMF accepts an uncreated clock argument. **Rule: a MAPL
  component under NUOPC must not read its clock before `INIT_USER`** (in
  `setServices` or custom `GENERIC::INIT_*` phases).
- **All MAPL realize work happens in RealizeProvided.** Boundary fields are
  offered `will provide`, so NUOPC expects them realized there; MAPL's
  accept-transfer passes are internal and unrelated to NUOPC's AcceptTransfer.

## 4. NUOPC boundary (`NuopcBoundary.F90`)

The MAPL hierarchy below the top-level component is opaque to NUOPC. The
boundary is the registry items at the top-level component's own level
(`comp_name == ''`): its declared imports and exports, and child exports it
explicitly re-exports (a `connections:` entry with `dst_comp: <self>`,
`dst_intent: export`). Propagated-only child exports stay hidden.

- `advertise_boundary`: each Field item is activated (NUOPC consumes boundary
  exports and produces boundary imports, so MAPL must allocate both) and
  `NUOPC_Advertise`d by short name, with StandardName and Units from the
  item's aspects. An import at this level with no primary (a child import that
  nothing inside provides and the component did not declare) is an error.
- `realize_boundary`: each advertised item is `NUOPC_Realize`d with the field
  of the same name in the driver's outer state; the field object is shared, so
  connectors read and write MAPL's data.
- Child imports of a declared import: a child import that nothing inside
  provides is propagated up and joins the top-level component's import family
  of the same name as a further member with its own field. MAPL would feed every
  member from the producer; here NUOPC fills only the declared import's field.
  `advertise_boundary` activates the other members, `collect_import_copies`
  pairs them with the declared field after allocation, and `copy_imports`
  (`ESMF_FieldCopy`) runs before `INIT_USER` and before each `RUN_USER`. The
  members must match the declared import in typekind and shape; no unit or
  regrid transform is applied.

## 5. Limitations

- Geometry: provide only. The top-level MAPL component must declare
  `mapl: geometry:`; the cap fails after `INIT_GEOM_B` otherwise. Accepting a
  geometry from NUOPC would move the realize block to `label_RealizeAccepted`
  and push the geometry with `MAPL_GridCompSetGeom`; an accepted geometry has
  no MAPL `GeomSpec`, and NUOPC transfers no vertical grid.
- One user run phase (`RUN_USER`); NUOPC run phases are not mapped to MAPL
  phase names.
- Restart: nothing triggers write-restart.
- Logging: MAPL logs through whatever pflogger setup the application provides
  (no `MAPL_Initialize`, no `mapl.yaml` logging configuration).
- Teardown finalizes but destroys nothing, as `CapDriver`.
- No unit tests: the cap needs a NUOPC driver. The `NUOPC_MAPL` prototype
  application is the test.
