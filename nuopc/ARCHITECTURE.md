# MAPL under NUOPC: the generic NUOPC model

**Audience:** coding agents and developers running MAPL components in a NUOPC application.
**Describes:** the MAPL3 line, branch `feature/#5255-generic-nuopc`.
**Verified against:** `MAPL` @ `f7d2012e` plus the split of the boundary, registry and graph paths (2026-11-25).

Up: [repository architecture](../docs/ARCHITECTURE.md), [AGENTS.md](../AGENTS.md).
Compare: the MAPL executable driver, [gridcomps/cap](../gridcomps/cap/ARCHITECTURE.md).

## 1. Purpose

`nuopc/` (library `MAPL.nuopc`) lets a NUOPC driver run a MAPL component as a
`NUOPC_Model`. A NUOPC application adds it with
`NUOPC_DriverAddComp(driver, "OCN", SetServices, hconfig=...)`, where
`SetServices` is `mapl_GenericNuopcModel_mod`'s and the hconfig configures
the MAPL component (section 2.1).

The MAPL component is an ordinary MAPL component, written for MAPL
applications: its YAML is the one a MAPL application would use and carries no
NUOPC-specific information. It lists every NUOPC import and export (section 4).
All NUOPC adaptation is in `nuopc/`; the user writes no NUOPC component.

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
  the driver. The generic layer has no NUOPC code: nothing in MAPL depends on
  this directory.

### 2.0 What the bridge uses from MAPL

The bridge has two layers:

- **Generic (in MAPL, `superstructure/generic/GraphBuilderExternal.F90`):** the
  boundary of a component whose imports an ESMF application writes and whose
  exports it reads. It knows nothing about NUOPC and is exported through
  `mapl_generic_api` as `MAPL_ExternalGetFieldNames`, `MAPL_ExternalGetFieldMetadata`,
  `MAPL_ExternalGetField`, `MAPL_ExternalHasGeom`, `MAPL_ExternalConnect` and
  `MAPL_ExternalMarkImportsUpdated`, on the component's outer `ESMF_GridComp`, with
  only ESMF types and names in the interface. It belongs to the `GraphBuilder`
  layer and uses only public interfaces of `GraphBuilder`, the graph core and
  `OuterMetaComponent`; it changes none of them.
- **NUOPC-specific (this directory):** the cap, its phase schedule, and
  advertising and realizing the boundary Fields in NUOPC states.

On the graph path, `nuopc/` uses only public MAPL interfaces: `mapl_generic_api`
(`mapl_GridCompCreate`, `mapl_GenericSetServices`, `MAPL_External*`),
`mapl_component_api` (`MAPL_GriddedComponentDriver`, `MAPL_DriverInitializePhases`),
`mapl_enums_api` and `mapl_esmf_api` (`MAPL_HConfigMerge`).

Until MAPL runs on the graph only, the cap also has the registry path,
`NuopcRegistryBoundary.F90`, and chooses between the two with `graph_mode()`.
That path and the choice are the only places that use generic-layer internals:
`mapl_GraphMode_mod`, `mapl_StateRegistry_mod`, `mapl_MultiState_mod`, and in
`NuopcRegistryBoundary.F90` the registry and spec classes
(`mapl_VirtualConnectionPt_mod`, `mapl_VirtualConnectionPtVector_mod`,
`mapl_ExtensionFamily_mod`, `mapl_StateItemSpec_mod`, `mapl_StateItemAspect_mod`,
`mapl_FieldClassAspect_mod`, `mapl_StandardNameAspect_mod`, `mapl_UnitsAspect_mod`,
`mapl_AspectId_mod`, `mapl_ActualConnectionPt_mod`). Going graph-only deletes
that file and those uses.

### 2.1 Configuration

The NUOPC driver passes, as the model's hconfig, either:

- the MAPL component's configuration itself, or
- a wrapper naming its YAML file under `config_file`, the key a MAPL parent
  uses for a child:
  ```yaml
  config_file: ocn.yaml   # the component's MAPL YAML, unchanged
  ```

For a file, `GenericNuopcModel` does what a MAPL parent does for a child
(`parse_child`, `add_child_by_spec`): it loads the file and merges the
wrapper's other keys in with `merge_hconfig` (the component's keys win, the
wrapper's `mapl:` section is ignored). `config_file` itself is not passed on.
A missing file fails in `SetServices`, naming the path and the model; a
relative path resolves against the working directory.

The NUOPC driver's component label names the MAPL component, as a MAPL
parent's `children:` key names a child.

## 3. Phase schedule

| NUOPC label | MAPL work |
|---|---|
| `label_Advertise` | `INIT_SET_CLOCK` if the model already has a clock; `INIT_ADVERTISE`; advertise the boundary (section 4) |
| `label_ModifyAdvertised` | `INIT_MODIFY_ADVERTISED` |
| `label_RealizeProvided` | `INIT_GEOM_A`, `INIT_GEOM_B`, geometry check, `INIT_REALIZE_PROVIDED`, `INIT_ACCEPT_TRANSFER`, then share the imports (section 4), then `INIT_REALIZE_ACCEPTED`, `INIT_REALIZE_PROVIDED`, `INIT_ACCEPT_TRANSFER`, `INIT_REALIZE_ACCEPTED`, `INIT_GRAPH_FREEZE` (the order of `GENERIC_INIT_PHASE_SEQUENCE`); realize the boundary. On the graph path the imports are wired and the exports completed between the first `INIT_REALIZE_PROVIDED` and `INIT_ACCEPT_TRANSFER` instead (section 4.1) |
| `label_SetClock` | if not done at Advertise: copy the model clock into the driver; `INIT_SET_CLOCK` |
| `label_DataInitialize` | `INIT_READ_RESTART`, `INIT_USER`; timestamp exports; `InitializeDataComplete` |
| `label_CheckImport` | imports must be at the model clock's current time |
| `label_Advance` | graph path only: mark the declared imports updated (section 4.1); `RUN_USER`, `RUN_CLOCK_ADVANCE`, driver `clock_advance` (as `CapDriver`); NUOPC advances the model clock |
| `label_Finalize` | driver `finalize` |

Deviations from `GENERIC_INIT_PHASE_SEQUENCE`, forced by NUOPC:

- **The clock, two paths.** NUOPC sets a model's internal clock at `IPDvXp07`
  (SetClock), after RealizeAccepted, unless it is already present, and a
  specialization cannot see the clock the driver passes to earlier phases.
  - *Early (normal MAPL order):* if the NUOPC driver gives the model a clock
    before initialization (`NUOPC_CompSetClock(model, clock)` after
    `NUOPC_DriverAddComp`), `INIT_SET_CLOCK` runs at Advertise, before
    `INIT_ADVERTISE`, as under the MAPL cap. This is the recommended setup:
    the MAPL component may then use its clock as in a MAPL application.
  - *Late (fallback):* otherwise `INIT_SET_CLOCK` runs in `label_SetClock`,
    just before DataInitialize. MAPL's own init phases up to
    `INIT_GRAPH_FREEZE` do not read the clock, and ESMF accepts an uncreated
    clock argument, but **the MAPL component must not read its clock before
    `INIT_USER`** (in `setServices` or custom `GENERIC::INIT_*` phases).

  The ESMF log records which path ran (`<model>: MAPL clock set at
  Advertise|SetClock`).
- **All MAPL realize work happens in RealizeProvided.** Boundary fields are
  offered `will provide`, so NUOPC expects them realized there; MAPL's
  accept-transfer passes are internal and unrelated to NUOPC's AcceptTransfer.

## 4. NUOPC boundary, registry path (`NuopcRegistryBoundary.F90`)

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
  of the same name as a further member with a field of its own. MAPL connects a
  producer to every member of such a family; here NUOPC is the producer and
  fills only the declared import's field, which is the family's primary.
  `advertise_boundary` activates the other members, and `share_imports` then
  connects each member to the primary with `StateItemSpec%connect`, as MAPL
  connects an export to the imports it feeds: the member drops its own field
  and takes the primary's. The child therefore reads the same memory NUOPC
  writes, with no copy and no second buffer.
  - **When:** after the first `INIT_ACCEPT_TRANSFER` (the primary is allocated and
    the geometry is set) and before the `INIT_REALIZE_ACCEPTED` that puts the
    members' fields into their components' states, which is where MAPL connects
    the imports of a child to a producer in the parent.
  - **No conversion:** an import is shared only if it needs no conversion
    (`needs_extension_for` is false for every aspect: units, typekind, geometry,
    vertical grid, ...). A member that differs in such an aspect is an error
    that names the aspects; declare the same item in both. The bridge has no
    coupler to convert the data.

### 4.1 The graph path (`NuopcBoundary.F90`)

When the graph mode is `GRAPH` (`mapl_GraphMode_mod`), the cap uses the generic
boundary interface (section 2.0) instead of the registry. The boundary is the
same: the top component's declared Field imports and exports, and its
re-exports; an export port with a qualified name (`<child>/<name>`) is a
descendant's export passed up and stays hidden; a descendant's import that
nothing provides and the component did not declare is the same error.

- `advertise_boundary_fields`: `NUOPC_Advertise` for each name from
  `MAPL_ExternalGetFieldNames`, with standard name and units from
  `MAPL_ExternalGetFieldMetadata` (the item's descriptor).
- `MAPL_ExternalConnect`, between the first `INIT_REALIZE_PROVIDED` and
  `INIT_ACCEPT_TRANSFER`:
  - each declared import is connected to every same-name import of a
    descendant, directly or through the extension chain a connection would
    build, and its Field is completed. The descendant's state takes its Field
    from the declared import, so it reads the memory NUOPC writes. Unlike
    `share_imports`, a descendant that needs a conversion (units, typekind,
    ...) is converted, not an error.
  - each boundary export (declared or re-exported) gets a complete Field:
    NUOPC reads it and nothing in the graph consumes it.
- `realize_boundary_fields`: `NUOPC_Realize` with `MAPL_ExternalGetField`, the
  item's own Field under its boundary name.
- `MAPL_ExternalMarkImportsUpdated`, in `label_Advance` before the user run: the
  graph then runs the conversions to descendants' imports again at the pull
  before the component's run. Without it a conversion would not know that
  NUOPC wrote.

The graph mode, graph-owned states and extension materialization are
process-wide switches that only test code sets today; `NUOPC_MAPL_GRAPH=1`
sets them in the prototype application. All MAPL components in the process
then use the graph.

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
- The late-clock path keeps the rule above; only a NUOPC driver that sets the
  model clock early gives the normal MAPL order.
- No NUOPC-specific interface settings exist yet; when one is needed it comes
  from the NUOPC driver side (a reserved key in the wrapper hconfig that is not
  passed on, NUOPC attributes, or ESMF Info), never from the component's YAML.
- `GenericNuopcModel` itself has no unit test: it needs a NUOPC driver. The
  `NUOPC_MAPL` prototype application and its `scripts/test_nuopc_mapl.sh` test
  it (section 6).

## 6. Build and tests

**Build option.** `BUILD_WITH_NUOPC` (cache variable, `cmake/CheckNuopc.cmake`):

| Value | Effect |
|---|---|
| `AUTO` (default) | Build `nuopc/` if the compiler can use the NUOPC modules the bridge needs (`cmake/support_for_nuopc.F90`: `NUOPC`, `NUOPC_Model` and the labels used here); otherwise skip it |
| `ON` | Build it; stop with an error if those modules are not usable |
| `OFF` | Do not build it |

The configure log shows the decision (`NUOPC bridge (nuopc/): TRUE|FALSE`). The
NUOPC_MAPL prototype links `MAPL.nuopc` and needs it built.

**Boundary tests.** `nuopc/tests/Test_NuopcBoundary.pf` (ctest `MAPL.nuopc.tests`,
label `ESSENTIAL`, built with the other pFUnit tests when `PFUNIT_FOUND`) tests
`NuopcBoundary.F90` and `NuopcRegistryBoundary.F90` without a NUOPC driver. Each test creates a MAPL component
from a YAML file under `nuopc/tests/scenarios/`, drives it with MAPL phase
indices as `GenericNuopcModel` does (`SET_CLOCK`, `ADVERTISE`, boundary, then the
realize phases), and advertises and realizes into plain ESMF states:

| Test | Checks |
|---|---|
| declared items | the top component's imports and exports, with standard names and units, and nothing else, are advertised |
| re-exported child exports | only a re-exported child export is advertised, under the re-export's name |
| undeclared child import | the error for an import nothing provides and the top component does not declare; exports are unaffected |
| realized fields | after realization the NUOPC field and the MAPL field are the same data, in both directions |
| same-name child import | one NUOPC import for the family; after `share_imports` the child's import is the declared field (same memory, both directions) |
| mismatched same-name child import | `share_imports` fails, naming the differing aspect (`TYPEKIND`) |
| graph path: the same scenarios | the boundary, the undeclared-import error, the shared fields (NUOPC, declared, child) and complete boundary Fields; and, unlike the registry path, the typekind conversion that follows a marked update |

**Prototype tests.** `scripts/test_nuopc_mapl.sh` in the NUOPC_MAPL prototype
runs the full configurations through a real NUOPC driver.
