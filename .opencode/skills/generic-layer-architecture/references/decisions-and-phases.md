# Generic layer: previous decisions and phases

Part of skill `generic-layer-architecture` (`.opencode/skills/generic-layer-architecture/SKILL.md`).
Old `docs/generic/ARCHITECTURE.md` sections: 5, 6. Headings keep the old section numbers; "§N" in the text is an old number
(the table in `SKILL.md` and the stub `docs/generic/ARCHITECTURE.md` map them to files).

## 5. Previous architectural decisions (this layer, non-graph)

Each item below cites the `openspec/changes/archive/` directory that
is the primary record (removed from the tree; read it with `git show
graph-phase-5-archive:openspec/changes/archive/<date>-<name>/design.md`, or
`proposal.md`; the `<date>-<name>` in each citation below is the directory name) before making a related change — this is a pointer list, not
a restatement of the reasoning.

- **Standard-name enforcement**
  (`openspec/changes/archive/2026-09-24-enforce-standard-name-convention/`,
  landed spec: `openspec/specs/generic/standard-name-enforcement/spec.md`).
  A connected Import/Export pair's `standard_name` values must agree
  (when both are declared and non-wildcard); disagreement is fatal
  under strict `ValidationMode`, a warning otherwise. Matching
  `standard_name` also back-fills `long_name`/`units` from the
  `FieldDictionary`. Implemented on the legacy side via
  `StandardNameAspect.F90`'s `matches()`; the graph-native
  `StandardNameCharacteristic` (landed Phase 12, `graph/
  characteristics/`) implements the equivalent detection but — per
  skill `graph-architecture`, `references/characteristics-and-transforms.md` — has no real
  `build_transform` repair step yet (any genuine mismatch on this axis
  fails loudly rather than converting).
- **Field-dictionary use in scenario tests**
  (`openspec/changes/archive/2026-09-24-use-field-dictionary-in-scenario-tests/`).
  `MAPL.generic.scenarios` runs under strict `ValidationMode`
  process-wide (`Initialize_strict`); every other pFUnit suite here
  still uses the permissive default (`Initialize`). `ValidationMode` is
  a process-wide singleton set once at `EXTRA_INITIALIZE` time — it
  cannot vary per-test within one executable, which is why
  `MAPL.generic.components.quiet` had to be split into its own
  executable (§4.2 in `build-and-test.md`) rather than just filtering within `.components`.
- **Expression vertical-dim-spec resolution**
  (`openspec/changes/archive/2026-09-22-derive-expression-vertical-dim-spec/`,
  landed spec: `openspec/specs/generic/expression-vertical-dim-resolution/
  spec.md`). An `expression` item's unspecified vertical dim spec
  resolves from its referenced variables' agreeing stagger, treated as
  a resolution *candidate*, not a fixed authoritative value — declaring
  `vertical_dim_spec` explicitly on the expression item is required
  only when it references no variables.
- **Expression field-name propagation**
  (`openspec/changes/archive/2026-09-21-expression-field-name-propagation/`,
  landed spec: `openspec/specs/generic/field-name-propagation/spec.md`).
  Governs how a referenced field's real name flows into an expression's
  own formula evaluation (`EvalTransform.F90`).
- **Extension-registry visibility**
  (`openspec/changes/archive/2026-09-17-extension-registry-visibility/`).
  Governs which `ExtensionFamily` members (primary vs. derived specs)
  are visible under which short name in a user-facing `ESMF_State` —
  the `ExtensionFamily.F90` header comment ("primary/base item spec is
  tracked separately to enable control of which will appear in user
  states") is this decision's direct implementation.
- **Internal/memory checkpoint**
  (`openspec/changes/archive/2026-08-26-internal-checkpoint/`,
  `openspec/changes/archive/2026-08-26-add-memory-checkpoint/`, landed
  spec: `openspec/specs/internal-checkpoint/spec.md`). Defines restart
  I/O for `internal` state specifically (as opposed to import/export),
  and an in-memory (non-file) checkpoint mechanism
  (`ensure_memory_checkpoint.F90`/`get_memory_checkpoint_state.F90`,
  `RestartHandler.F90`). `CheckpointControls.F90`'s four independent
  flags (`import`/`export`/`internal`/`bootstrap`) are this decision's
  direct data representation.
- **GriddedComponentDriver integration lifecycle**
  (`openspec/changes/archive/2026-09-20-griddedcomponentdriver-integration-lifecycle/`).
  Governs how a child's `GriddedComponentDriver` (owned by
  `superstructure/component/`, §2.5 in `interfaces-and-graph-seam.md`) participates in this layer's own
  init/run phase sequencing — relevant whenever touching
  `OuterMetaComponent/run_children.F90`,
  `OuterMetaComponentDriverResolver.F90`, or `get_child_driver.F90`.
- **Grid blurring**
  (`openspec/changes/archive/2026-09-15-grid-blurring/`). A
  geometry-aspect-adjacent capability; read that proposal directly if
  touching `GeomAspect.F90`/`GeomAspect/make_transform.F90`.
- **Component-hierarchy foundation**
  (`openspec/changes/archive/2026-09-15-component-hierarchy-foundation/`).
  The original design establishing `OuterMetaComponent` owning both a
  `ComponentGraph` and a legacy `StateRegistry` side by side — the
  architectural decision that makes §2.1-§2.4 in `interfaces-and-graph-seam.md` of this skill (and the
  whole graph/legacy coexistence this layer implements) possible in
  the first place. Read this one first if the "why does
  `OuterMetaComponent` own both?" question comes up.

## 6. Completed phases and outstanding work (cross-reference)

This layer (everything in this skill, i.e. *not* `graph/`) is **stable,
legacy, and still load-bearing** — it is not itself undergoing active
phase-based development the way `graph/` is. The relevant "work" from
this skill's perspective is tracked entirely on the *graph* side, as
prerequisites for eventually retiring parts of this layer. See
skill `graph-architecture` ("Roadmap pointer" in `references/decisions.md`) for a roadmap pointer and
`docs/graph/spec/20-implementation-roadmap.md` §20.4 for the
authoritative phase list. The two facts from that list most relevant to
this skill:

- **Phase 6a (legacy `StateRegistry` retirement) has an explicit,
  five-item prerequisite list** (`docs/graph/spec/
  20-implementation-roadmap.md` §20.4.11) that has **not** been
  satisfied as of this skill's writing — do not treat any part of
  `registry/`, `connection/`, or `specs/`'s aspect hierarchy as
  deprecated or scheduled for near-term removal. There is no removal
  date; only a prerequisite list, still in progress on the graph side.
- **Phases 7a (Bracket→Field), 7b (Expression), and 7c (Wildcard) are
  landed** (archived under `openspec/changes/archive/2026-10-20-…`/
  `2026-10-21-…`). The graph-native path resolves those item classes
  without routing through this layer's `BracketClassAspect`,
  `ExpressionClassAspect`/`EvalTransform`, or `WildcardClassAspect`;
  those classes remain here as the legacy implementation. Service is
  excluded from graph resolution (being retired in favor of callbacks).
  `VectorBracketClassAspect` (vector-shaped bracket→vector) has no graph
  counterpart and remains legacy-only; the compiled `to_itemtype` in
  `ComponentSpecParser/` does not parse `'vector_bracket'`, though a
  stray `superstructure/generic/to_itemtype.F90` copy (not in the build)
  does.

No other outstanding work specific to this skill's directories was
found in this pass's `openspec/changes/` survey — every other archived
change touching `specs/`/`registry/`/`connection/`/`transforms/`/
`vertical/`/`ComponentSpecParser/` (§5 above) is fully landed, with no
open follow-up filed against it.
