Each task is one session. "Independent" means it needs no earlier task of
this change and can run in parallel with the other independent tasks. Graph
unit tests go in `superstructure/generic/graph/tests/` (`MAPL.generic.graph`),
GraphBuilder and scenario tests in `superstructure/generic/tests/`. Every
task: gfortran and ifx `ESSENTIAL` pass; no source comment cites this change.

## 1. Records (docs only)

- [ ] 1.1 *(independent)* Observations in `docs/mapl3/vertical-alignment.md`:
  the legacy conservative path passes level centers where
  `compute_conservative_map` expects edges, and CONSERVATIVE is
  unreachable from YAML. Rows in `docs/graph/scenario-parity.md`
  ("Legacy and graph behavior differences"): `log` default coordinate,
  `undefined` out-of-range default, model-grid sameness, `vertical_regrid:`
  ignored in registry mode. Done when the link checker passes.

## 2. Auxiliary inputs for chain steps

- [ ] 2.1 *(independent)* Request type in `graph/`: port name, component
  name, item short name, goal `StateItemCharacteristicMap`; a vector of
  requests; `to_string` for messages. Unit test: construct, copy (gfortran
  polymorphic-copy case), format.
- [ ] 2.2 `StateItemCharacteristic%auxiliary_input_requests(goal, tip, requests, rc)`,
  default none. Unit test: a base characteristic answers none. Depends 2.1.
- [ ] 2.3 Abstract resolver interface in `graph/` (resolve a request to a
  NodeId, or unresolved with a reason). `build_chain` takes an optional
  resolver; per step it asks the characteristic for requests, resolves,
  binds each port and adds the edge; an unresolved request makes the step
  unsupported with the request text, leaving no orphan nodes. Tests in
  `Test_ExtensionResolution.pf` with a fake resolver: bound port and edge;
  unresolved request; no requests unchanged. Depends 2.2.
- [ ] 2.4 Freeze check: a declared required input port that is unbound fails
  freeze naming step and port (check whether `validate_network` already
  does; add the test either way). Visualization export lists auxiliary
  edges (test on the exported graph). Depends 2.3.
- [ ] 2.5 `ModelVerticalGrid` records the declaring component's name
  (`parse_vertical_grid`), with an accessor. Unit test. No legacy behavior
  change. *(independent)*
- [ ] 2.6 GraphBuilder resolver: find the named export in the named
  component's export ports (including propagated child exports), call the
  ordinary find-or-build extension chain to the goal, return the final
  NodeId; pass it to every `build_chain` call. Tests in
  `superstructure/generic/tests/`: direct bind, adapted bind (geometry and
  units), reuse by two consumers, missing export, export declared in a
  sibling advertised later. Depends 2.3. Keep in house: touches connect
  ordering.

## 3. Vertical regrid parameter

- [ ] 3.1 *(independent)* Parameter type in `graph/` (`method`, `coordinate`,
  `extrapolation`, each with an unset state), defaults resolution
  (Decision 5), `to_string`, and the `conservative`+`log` check. Unit tests
  for every default and the refusal.
- [ ] 3.2 YAML `vertical_regrid:` on imports (`parse_var_specs`) and the
  `make_VariableSpec` keyword; carried to the import's
  `VerticalGridCharacteristic`; joins the import side of `get_signature`.
  Registry mode ignores it. Tests: parse, signature differs, unknown value
  is a parse error naming the legal values. Depends 3.1.
- [ ] 3.3 History collection key `vertical_regrid:` applied to every import
  of the collection (next to `regrid:` in
  `HistoryCollectionGridComp_private.F90`). Test on a collection YAML.
  Depends 3.2.
- [ ] 3.4 Provider note: a recorded vertical method on a Field/FieldBundle
  Info (MAPL setter/getter pair), harvested like the regridder param; used
  when the consumer declares none; both declaring is incompatible. Tests on
  the characteristic. Depends 3.1.

## 4. Column kernels and Transforms

- [ ] 4.1 *(independent)* Pure column kernels, R4 and R8: linear in value or
  log with `undefined`/`nearest` and MAPL2's undefined-neighbor rule;
  conservative overlap with partial coverage and undefined layers. Unit
  tests on hand-computed columns, including increasing and decreasing
  coordinates, all-below-ground, and a column-integral check.
- [ ] 4.2 `VerticalColumnRegridTransform` uses the 4.1 linear kernel and the
  parameter: `log`, `undefined` default, `nearest` opt-in. Update the
  existing nearest-value test to declare `nearest`; add an undefined test.
  Depends 3.1, 4.1.
- [ ] 4.3 New live-coordinate Transform (Decision 4): ports `source_field`,
  `destination_field`, optional `source_coordinate`,
  `destination_coordinate`; centers from edges for linear, edges for
  conservative; per-column weights at each compute; Field and VECTOR; R4/R8
  with R4 coordinates. Stand-alone tests: model to fixed, fixed to model,
  model to model, changed coordinate, mixed orientation, vector. Depends
  4.1.

## 5. The characteristic

- [ ] 5.1 `VerticalGridCharacteristic`: model-grid sameness (Decision 7) in
  `needs_extension_for`. Tests: shared grid, two declarations by one
  component, different components. Depends 2.5.
- [ ] 5.2 `VerticalGridCharacteristic`: build the 4.3 step when either side
  is a model grid and answer its auxiliary-input requests (source coordinate
  on the tip's geometry in the other side's units, edge stagger; the
  destination coordinate when the import's grid is a model grid);
  conservative with a fixed side is unsupported. Unit tests with a fake
  resolver. Depends 2.3, 3.2, 4.3, 5.1.
- [ ] 5.3 Scenarios: `vertical_regridding_2` and `vertical_regridding_3`
  ready (table entries and `expectations.yaml`); a new scenario model to
  fixed pressure with a non-constant profile and one column below the
  surface (value check: interpolated and undefined); a model-to-model
  scenario. Depends 2.6, 5.2.
- [ ] 5.4 Skill and doc updates: `.opencode/skills/graph-architecture/references/`
  `characteristic-details.md`, `transforms-implementation.md`,
  `build-transform-coverage.md`, `known-limitations.md`,
  `extension-chains-and-materialization.md`; `docs/mapl3/vertical-alignment.md`
  (graph path, defaults); "Verified against" lines. Depends 5.3.

## 6. Vertical delta-back operator

- [x] 6.1 *(independent)* Stand-alone vertical delta-back Transform in
  `graph/transforms/` (Decision 8): ports `value`, `snapshot`,
  `weight_invoker`, `weight_owner`, `owner`; cumulative-weight remap;
  orientation from each field; undefined and invalid-weight handling;
  scaling warning. Tests: 91 to 72 budget closure, no change, opposite
  orientations, equal levels equal the same-grid formula, zero-weight
  column, different geometries refused, R4 and R8.
- [x] 6.2 `docs/graph/callbacks.md` ("What is not built yet") names the
  operator as the vertical piece for slice 3 and the named error for a
  combined pair. Depends 6.1.

## 7. ExtData hybrid-sigma files

- [ ] 7.1 Edge-pressure computation from `ak`, `bk` and a PS field, as an
  ExtData-owned export updated with the item's time interpolation. Unit test
  on a small grid. Keep in house.
- [ ] 7.2 With `enable_vertical_regrid` and a hybrid-sigma file, the export's
  vertical grid is a model grid declared by ExtData naming the 7.1 field;
  the rule's vertical method is recorded on the export (default
  `conservative`). Without the key, unchanged. Depends 2.5, 3.4, 7.1.
- [ ] 7.3 End-to-end test: a small hybrid-sigma file into a consumer on
  another model grid in graph mode, column-integral check; registry-mode
  run of the same case unchanged. Depends 5.2, 7.2.
