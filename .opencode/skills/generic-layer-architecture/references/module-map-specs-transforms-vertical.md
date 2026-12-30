# Generic layer: specs, transforms, vertical

Part of skill `generic-layer-architecture` (`.opencode/skills/generic-layer-architecture/SKILL.md`).
Old `docs/generic/ARCHITECTURE.md` sections: 1.6, 1.7, 1.8. Headings keep the old section numbers; "§N" in the text is an old number
(the table in `SKILL.md` and the stub `docs/generic/ARCHITECTURE.md` map them to files).

### 1.6 `specs/` — the `ComponentSpec`/`VariableSpec`/aspect type hierarchy (42 `.F90` files, 10,971 lines incl. `GeomAspect/`, `VerticalGridAspect/` — largest subdirectory)

This is the metadata model the legacy coupler (and, for a handful of
axes, the parser) dispatches on. Three loosely-layered families:

**Spec containers** (what a component declares):
- `ComponentSpec.F90` — a component's full declaration: children,
  variables, connections, geometry spec, set-services reference.
- `ChildSpec.F90` + `ChildSpecMap.F90` — one child's declaration
  (name, YAML source, geometry-inheritance mode).
- `VariableSpec.F90` (plus `VariableSpecTag.F90`, `VariableSpecMemberMap.F90`,
  `VariableSpecVector.F90`, `VariableSpec_private.F90`) — one
  import/export's full declaration: name, units, typekind, ungridded
  dims, standard name, restart mode, and (per `openspec/changes/
  archive/2026-09-18-composite-state-spec`) a polymorphic map of
  declared composite *members* of itself, keyed by name
  (`VariableSpecMemberMap`, templated over the bare marker type
  `VariableSpecTag` specifically to let `VariableSpec` contain a map of
  its own type without a circular module dependency — see that file's
  own header comment and `design.md` "Decisions").
- `DeferredCharacteristics.F90` — the set of characteristics a
  `VariableSpec` marks deferred (`deferred=` on `MAPL_GridCompAddSpec`;
  markers `DEFERRED_UNGRIDDED_DIMS`, `DEFERRED_TYPEKIND`,
  `DEFERRED_VERTICAL_GRID`, `DEFERRED_VERTICAL_STAGGER`,
  `DEFERRED_VERTICAL_ALIGNMENT`). It replaces the five `*_deferred` logical
  flags; the graph side is in skill `graph-architecture`,
  `references/characteristic-status-and-harvest.md`.
- `GeometrySpec.F90`, `GridSpec.F90` — declared geometry (grid kind,
  resolution, or "inherit from parent").
- `CheckpointControls.F90` — four independent boolean flags
  (`import`/`export`/`internal`/`bootstrap`) controlling which
  categories of state participate in restart I/O.

**Resolved state-item model** (what a connection actually resolves
against):
- `StateItemSpec.F90` — the resolved, in-memory representation of one
  state item: an `AspectMap` of its `StateItemAspect` values, its
  `ESMF_StateIntent_Flag`, its dependency list
  (`VirtualConnectionPtVector`), and (per the "merged from
  StateItemExtension" comment at `StateItemSpec.F90:40-44`) direct
  producer/consumer tracking — a `ComponentDriverVector` of consumers
  and a single `producer` pointer, used by the legacy coupler to know
  which `ComponentDriver` computes/depends on this spec.
- `StateItemSpecVector.F90`, `StateItemSpecPtrVector.F90`,
  `StateItemSpecMap.F90` — containers.

**`StateItemAspect`/`ClassAspect` family** (the per-axis metadata
values a `StateItemSpec` carries in its `AspectMap`, and the
connection-compatibility rules between them):
- `StateItemAspect.F90` — abstract base. Its header comment
  (`StateItemAspect.F90:2-30`) documents the full allowed-connection
  table between `simple`/`mirror`/`timedep` aspect kinds and when a
  coupler is required — read this comment directly before changing any
  `can_connect_to`/`matches` override.
- `ClassAspect.F90` — abstract subclass distinguishing a state item's
  *structural class* (plain field vs. one of the special subclasses
  below) from its other (`GeomAspect`/`UnitsAspect`/etc.) metadata.
  Concrete subclasses, one per YAML `class:` value:
  - `FieldClassAspect.F90` (+ `FieldClassAspect_smod.F90`) — ordinary
    field; `matches_a` accepts another `FieldClassAspect` or a
    `WildcardClassAspect`.
  - `FieldBundleClassAspect.F90`, `StateClassAspect.F90` — bundle/state
    structural classes.
  - `VectorClassAspect.F90` (+ `ActualPtFieldAspectMap.F90`) — a
    multi-component vector quantity.
  - `WildcardClassAspect.F90` — matches any structural class (used for
    the catch-all export side of a wildcard import).
  - `ServiceClassAspect.F90` — a callable service, not a data value.
  - `BracketClassAspect.F90`, `VectorBracketClassAspect.F90` — a
    time-interpolation bracket (2-field/2-fieldbundle holding adjacent
    time levels + weights); legacy's own shape-changing conversion to
    an ordinary field/vector (`TimeInterpolateTransform.F90`). The
    graph-native layer's analogous but independently-implemented
    `ItemShapeCharacteristic`/`BracketTimeInterpolationTransform`
    (`BRACKET`→`FIELD` only, landed Phase 7a) is a **separate, parallel
    mechanism** — see §2.4 in `interfaces-and-graph-seam.md`/§6 in `decisions-and-phases.md` for how the two relate.
  - `ExpressionClassAspect.F90` — a computed (formula-driven) item;
    see `openspec/specs/generic/expression-vertical-dim-resolution/
    spec.md` for the one landed cross-cutting rule governing it
    (§1.7 below).
- Value aspects (one per metadata axis, each a concrete
  `StateItemAspect` subclass with its own `can_connect_to`/`matches`
  compatibility rule): `UnitsAspect.F90`, `TypekindAspect.F90`,
  `UngriddedDimsAspect.F90`, `GeomAspect.F90` (+ submodule directory
  `GeomAspect/make_transform.F90`), `VerticalGridAspect.F90` (+
  submodule directory `VerticalGridAspect/make_transform.F90`),
  `AttributesAspect.F90`, `StandardNameAspect.F90`,
  `QuantityTypeAspect.F90`, `ConservationAspect.F90`,
  `NormalizationAspect.F90`.
- `AspectId.F90`, `AspectStatus.F90` — small supporting enums/ids used
  by `AspectMap` to key and status-tag aspect entries.

**[ASSUMPTION]** The `specs/` family's `StateItemAspect`/`ClassAspect`
hierarchy and the graph-neutral `graph/characteristics/
StateItemCharacteristic` hierarchy (`docs/graph/README.md`'s
`characteristics.md`) are **structurally parallel but code-independent
reimplementations** of largely the same axis list (units, typekind,
geometry, ungridded dims, standard name, quantity type, conservation,
normalization, item-shape/bracket). This parallel-reimplementation
relationship is stated directly in multiple places already read this
session (skill `graph-architecture`, `references/characteristics-and-transforms.md`, characteristics table,
`docs/graph/GLOSSARY.md`, and the Phase 7a proposal's "No change to
legacy `ClassAspect`" impact note) — treated as verified, not an
assumption of this pass, but flagged because no single file states "these
two hierarchies are intentionally kept separate forever"; the roadmap's
own framing is that the graph-native side is being built up to
eventually make the `specs/` aspect side removable (Phase 6a), not that
the two will coexist indefinitely.

### 1.7 `transforms/` — concrete data converters, legacy `ExtensionTransform` family (15 files + 1 note, 3211 lines)

| File | Responsibility |
|---|---|
| `TransformId.F90` | Small id/key type identifying a transform instance. |
| `ExtensionTransform.F90` | Abstract base (legacy coupler's transform interface — distinct from, and not a parent of, the graph-native `mapl_Transform_mod` the graph layer defines independently). |
| `NullTransform.F90` | No-op placeholder, used so a function returning an `ExtensionTransform` can allocate a return value under error conditions. |
| `ExtendTransform.F90` | A near-no-op transform used when an export simply "mirrors" an aspect value onto a differently-typed import (no real data conversion). |
| `TransformVector.F90` | gFTL vector of `class(ExtensionTransform)`. |
| `RegridTransform.F90` | Horizontal regrid (via `MAPL_FieldClone`/`MAPL_FieldGet`, ESMF regrid handles). |
| `VerticalRegridTransform.F90` | Vertical regrid, delegating to `superstructure/generic/vertical/` and `infrastructure/vertical/`. |
| `CopyTransform.F90` | Plain field copy (same shape/units/typekind — still routed through the coupler machinery for uniformity). |
| `ConvertUnitsTransform.F90` | Units conversion via `udunits2`. |
| `NormalizationTransform.F90` | Normalization-aspect-driven value rescaling. |
| `TimeInterpolateTransform.F90` | Bracket (2-field + weights) → ordinary field time interpolation — legacy's own implementation of the same operation Phase 7a's graph-native `BracketTimeInterpolationTransform` (in `graph/transforms/`) independently reimplements. |
| `EvalTransform.F90` | Expression (`ExpressionClassAspect`) formula evaluation. |
| `ExtensionTransformUtils.F90` | Shared helper procedures for the above. |
| `CouplerMetaComponent.F90`, `GenericCoupler.F90` | **Historically lived in `couplers/`** (see below); absorbed into `transforms/` per that directory's own `CMakeLists.txt` comment. The actual ESMF gridcomp wrapper around one `ExtensionTransform` instance, used to run a coupler as a genuine child gridcomp when a transform needs its own `Initialize`/`Run`/`Finalize` lifecycle rather than being called as a plain procedure. |
| `notes.md` | Free-form developer notes file; not a doc this pass restructured — read directly if touching this directory. |

**`couplers/` subdirectory is now empty** — its `CMakeLists.txt`
contains only the comment `# Sources moved to transforms/:
CouplerMetaComponent.F90, GenericCoupler.F90`. It is still listed in
the parent `CMakeLists.txt`'s `add_subdirectory(couplers)` (so CMake
configuration does not break), but contributes zero sources. Treat it
as a historical marker, not a live module group — do not add new files
there.

### 1.8 `vertical/` — vertical-grid types specific to the generic layer (2 files, 905 lines)

| File | Responsibility |
|---|---|
| `ModelVerticalGrid.F90` | `mapl_ModelVerticalGrid_mod` — a `StateRegistry`-aware vertical grid built from a component's own declared levels; pulls in nearly the whole `specs/` aspect family (see its own `use` list) because it must participate in the same aspect-matching machinery as any other `StateItemAspect`. |
| `FixedLevelsVerticalGrid.F90` | `mapl_FixedLevelsVerticalGrid_mod` — a vertical grid defined by an explicit, fixed list of levels (parsed from YAML `ESMF_HConfig`), extending the generic (non-layer-specific) `mapl_VerticalGridSpec_mod` from `infrastructure/vertical/vertical_grid/`. |

The genuinely generic vertical-grid machinery (`VerticalGrid`,
`VerticalGridSpec`, `VerticalGridFactory`, `VerticalCoordinateDirection`,
`VerticalStaggerLoc`, the actual regrid-method numerics —
`CSR_SparseMatrix`/`VerticalConservativeMap`/`VerticalLinearMap`) lives
in `infrastructure/vertical/vertical_grid/` and `infrastructure/
vertical/vertical/`, **not** in this directory — confirmed by
`vertical/CMakeLists.txt`'s own comment ("moved to infrastructure/
vertical/vertical/"). This directory holds only the two
layer-specific concrete grid types above.
