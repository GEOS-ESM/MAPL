# Generic layer: interfaces and the seam to the graph layer

Part of skill `generic-layer-architecture` (`.opencode/skills/generic-layer-architecture/SKILL.md`).
Old `docs/generic/ARCHITECTURE.md` sections: 2 (2.1-2.5). Headings keep the old section numbers; "§N" in the text is an old number
(the table in `SKILL.md` and the stub `docs/generic/ARCHITECTURE.md` map them to files).

## 2. Important interfaces and dependencies

### 2.1 Dependency direction among the subdirectories in this skill

```
specs/            <-- depended on by: connection/, registry/, transforms/,
                       vertical/, ComponentSpecParser/, OuterMetaComponent/
connection/       <-- depended on by: registry/ (StateRegistry uses Connection
                       indirectly via resolved specs), OuterMetaComponent/
                       (connect_all.F90), GraphBuilder_Connection{Resolution,
                       Matching,Destinations}_smod.F90, GraphBuilder_
                       ImportExportPropagation_smod.F90
registry/         <-- depended on by: OuterMetaComponent/ (owns one StateRegistry),
                       connection/ (SimpleConnection/MatchConnection/
                       ReexportConnection all `use mapl_StateRegistry_mod`),
                       vertical/ModelVerticalGrid.F90
transforms/       <-- depended on by: registry/ (StateRegistry_Actions_smod /
                       ExtensionFamily resolution builds transforms),
                       vertical/ (VerticalRegridTransform wraps
                       infrastructure/vertical/ numerics)
ComponentSpecParser/ <-- depended on only by OuterMetaComponent/ (add_child_by_spec.F90
                       and friends parse a child's YAML into a ComponentSpec)
```

No subdirectory here depends on `superstructure/generic/graph/` —
confirmed by grep (no `graph/` or `mapl_ComponentGraph_mod`/
`mapl_NodeId_mod`/`mapl_StateItemCharacteristic_mod` `use` statement
found in `specs/`, `connection/`, `registry/`, `transforms/`,
`vertical/`, or `ComponentSpecParser/`). The *only* files in this
directory tree that depend on the graph layer are the top-level
`GraphBuilder*.F90` files and `OuterMetaComponent.F90`/its submodules
(§2.4) — i.e. exactly the integration seam, nothing deeper.

### 2.2 `StateItemSpec`/`AspectMap` — the legacy coupler's central value type

A `StateItemSpec` (`specs/StateItemSpec.F90:30` onward) is the resolved
representation of one import or export. It carries:
- an `AspectMap` (keyed by `AspectId`) of `StateItemAspect` values —
  one entry per axis (units, typekind, geometry, class, ...), looked up
  via `get_aspect_order()`/`get_aspect_priorities()` to determine
  comparison/resolution order;
- its `ESMF_StateIntent_Flag` (import/export/internal);
- a `VirtualConnectionPtVector` of its own declared dependencies (for
  `expression`/composite items that reference other items);
- direct producer/consumer tracking: `producer` (the single
  `ComponentDriver` that computes this spec, if any) and `consumers`
  (every `ComponentDriver` that depends on it) — per the file's own
  comment, this was "merged from StateItemExtension," i.e. an earlier,
  separate type whose responsibility was folded in here.

Connection compatibility between two `StateItemSpec`s is decided
per-aspect, via each aspect's own `can_connect_to`/`matches` method —
**not** by a single top-level comparison. `StateItemAspect.F90`'s
header-comment table (simple/mirror/timedep × simple/mirror/timedep,
whether a coupler is required) is the one authoritative statement of
the cross-aspect-kind connection rules; read it directly, do not
re-derive it from individual aspect files.

### 2.3 `GRAPH_MODE_*` — who actually produces a component's `ESMF_State`

`superstructure/generic/graph/GraphMode.F90` (`mapl_GraphMode_mod`) is
the 3-way selector (a value per hierarchy) between the legacy path this skill
documents and the graph-native path `docs/graph/` documents:

| Mode | Behavior |
|---|---|
| `GRAPH_MODE_REGISTRY` (default) | Only `StateRegistry`/`transforms/` populate the real `ESMF_State`. Zero behavior change from before the graph layer existed. Used when no mode is configured: the framework default comes from the `mapl: graph_mode:` key (`graph/GraphModeConfig.F90`, `set_default_graph_mode`), a root component's own `graph_mode` hconfig key overrides it for its hierarchy, and a child that asks for another mode than its hierarchy is an error (`OuterMetaComponent/add_child_by_spec.F90`). Tests use the per-hierarchy setters of `HierarchyRegistry` (`set_hierarchy_graph_mode`); there is no process-global setter. |
| `GRAPH_MODE_BOTH` | Graph-native materialization runs *alongside* the legacy coupler, but never inserts into the same `ESMF_State` — readable only out of band, directly from the graph node's own payload. Used to compare the two paths with no collision risk. |
| `GRAPH_MODE_GRAPH` | Graph-native state population is the *sole* producer; the legacy coupler's population step is skipped for that component. The component tests also run in graph and both variants (`_graph`, `_both`); the known failures are listed in `graph_mode_known_failures.txt` and labelled PENDING. Unit-testable regardless. |

This skill's own subdirectories (`specs/`, `connection/`, `registry/`,
`transforms/`) run **unconditionally** regardless of `graph_mode()` —
legacy resolution (`StateRegistry%propagate_unsatisfied_imports`/
`propagate_exports`, `process_connections`) always executes; only
*whether the graph-native path also runs, and whether its result feeds
the real `ESMF_State`*, is gated by this selector. A mismatch detected
by a legacy aspect's own `can_connect_to`/`matches` (e.g.
`UngriddedDimsAspect`, which rejects disagreement unconditionally,
independent of `ValidationMode`) can hard-fail `process_connections()`
*before* `GraphBuilder`'s own resolution ever runs, regardless of
`graph_mode()` — a real, previously-encountered gotcha recorded in
`docs/graph/history/2026-10-session-narratives.md` (Phase 12 narrative, second surprise).

### 2.4 Lifecycle call sites where this layer calls into the graph layer

Verified in `OuterMetaComponent/initialize_advertise.F90` (also stated
from the graph side in skill `graph-architecture`, `references/lifecycle-and-ports.md` "Lifecycle call sites"; repeated here
because it is the one place this layer's own lifecycle code explicitly
calls out to `GraphBuilder`):

```
recurse()                              ! bottom-up: every child's own advertise pass first
run_advertise_hook(this)               ! GraphBuilder — creates StateItemNodes from VariableSpec
run_activate_hook(this)                ! GraphBuilder — connection resolution
run_propagate_hook(this)               ! GraphBuilder — import mirroring (graph-native analog of
                                        !   StateRegistry%propagate_unsatisfied_imports, below)
registry%propagate_unsatisfied_imports ! legacy — unchanged, still runs in parallel
registry%propagate_exports             ! legacy — unchanged
```

Both the legacy registry calls and the `GraphBuilder` hook calls run
unconditionally in sequence — the graph-native hooks do not replace the
legacy calls; they run *alongside* them, with `GRAPH_MODE_*` only
gating whether the graph-native result ends up in the real `ESMF_State`
(§2.3). Other `OuterMetaComponent` lifecycle submodules with their own
`GraphBuilder` call sites, by phase:
- `initialize_accept_transfer.F90` — `run_connect_hook`
  (post-connection-resolution convergence check).
- `initialize_graph_freeze.F90` — the hierarchy-wide `freeze()` call
  (see skill `graph-architecture`, `SKILL.md` "`NodeId` scope": "freeze() is one
  hierarchy-wide operation" account).
- `connect_all.F90` — drives legacy `Connection`/`StateRegistry`
  resolution; does not itself call `GraphBuilder` (confirmed by
  reading the file in this pass; graph-native connection resolution
  is driven entirely from `initialize_advertise.F90`'s hooks above).

### 2.5 `superstructure/component/` — a dependency, not a sibling-owned-the-same-way concern

`GriddedComponentDriver`, `ComponentDriver`, `ComponentDriverVector`,
`GriddedComponentDriverMap`, `GriddedComponentDriverVector`,
`ComponentDriverPtrVector` are all defined in `superstructure/
component/`, a **sibling** directory to `superstructure/generic/`, not
a subdirectory of it. `OuterMetaComponent` owns a
`GriddedComponentDriverMap` of its children and `StateItemSpec` tracks
`ComponentDriver` producer/consumer pointers directly — i.e. the
generic layer depends on `superstructure/component/`, never the
reverse. This dependency edge is real and load-bearing (confirmed by
`use mapl_GriddedComponentDriver_mod` appearing throughout
`OuterMetaComponent/`, `registry/`, `connection/`, and `vertical/
ModelVerticalGrid.F90`), but `superstructure/component/` itself is
**not documented by this skill** — it is a separate library with its
own CMake target, outside this pass's scope.
