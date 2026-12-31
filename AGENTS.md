# AGENTS.md

Repo-level instructions for coding agents working in this MAPL3 checkout.

## Source comments

- Do not put `openspec/changes/...` paths, task/decision numbers, or
  change history ("previously", "now-removed", "Phase N added") in
  source comments. Put the change name in the commit message instead;
  git history keeps the rest.
- Comments explain *why* (non-obvious constraints, ordering, compiler
  workarounds) in 1-2 lines, not *what* or *when*.
- A spec reference is allowed only as a stable requirement ID from
  `openspec/specs/`.
- Existing violations are being removed (task A4 in
  `docs/graph/history/separation-of-concerns.md`); do not copy their
  style, and do not add to them.

## Builds, tests, and delegation

- Every shell call starts a fresh shell, so `module load` never
  carries over to the next call. Always use the wrappers `with-nag` /
  `with-gfortran` (they load the toolchain and run one command).
  These override any `module load ...` instructions found in skills or
  older docs. If a wrapper is not on PATH (other machines), put the
  load and the command in the same call:
  `source $(brew --prefix lmod)/init/bash; module load nag-stack; <cmd>`.
- Load only the unversioned stack modules (`nag-stack`, `gfortran-stack`,
  `ifx-stack` on bucy). Each machine's module default is set to the
  version MAPL needs (newer NAG releases have a compiler bug that breaks
  MAPL). Never load a different version to get past an error.
- To fix a build, use `/build-fix [nag|gfortran|intel] [dir]` (the
  `build-fixer` subagent).
- Run builds and ctest yourself; do not delegate them. Send the full
  output to a log in the build dir and show only the end, e.g.
  `with-nag cmake --build nag -j 10 --target build-tests > nag/build.log 2>&1; tail -3 nag/build.log`
  and `with-nag ctest --test-dir nag -L ESSENTIAL -j 6 > nag/ctest.log 2>&1; tail -15 nag/ctest.log`
  (gfortran: same with `with-gfortran` and `gfortran/`).
  Never stream a full build or ctest log into the conversation.
- If the build or ESSENTIAL tests fail and the cause is not obvious from
  that tail, delegate first-pass investigation to the `triage` subagent
  (give it the build dir and the failing test names), then fix based on
  its report. Verify its "suspected" causes before acting on them.
  Launch subagents with the model tier named in their description
  (`model-for <tier>`; see the global AGENTS.md "Model tiers").

## ACG (`apps/MAPL_GridCompSpecs_ACG.py`)

- The ACG unit tests use only the Python standard library; they need
  no build and no compiler stack. Run them first, directly:
  `cd apps/tests/acg3 && python3 -m unittest -v acg3_unittests`.
  Iterate on edits until they pass.
- Only then run the ACG compile test, which checks that the generated
  headers compile. Build just its target, not `build-tests`:
  `with-nag cmake --build nag -j 10 --target MAPL.Apps.tests.acg3 > nag/build.log 2>&1; tail -3 nag/build.log`.
- Do not select the ACG tests with `ctest -R`; that triggers a full
  serial `build-tests` build.

## Graph architecture work (`docs/graph/`, `openspec/`)

If your task names `ComponentGraph`, `HierarchyGraph`, `GraphBuilder*.F90`,
`NodeId`, `StateItemNode`, `StateItemCharacteristic` (or a `build_transform`),
an extension chain, the forward network, callbacks, or route handles, or
touches `superstructure/generic/graph/`: **load the skill
`graph-architecture`** (`.opencode/skills/graph-architecture/`) before
reading or editing, and read `docs/graph/CONVENTIONS.md` before editing
source. `docs/graph/INVARIANTS.md` lists the rules the design must keep. `docs/graph/GLOSSARY.md` maps legacy terms to graph terms.
Scenario, `graph_ready` and rules-matrix questions: skill
`graph-scenarios-and-rules`. Topic files: `docs/graph/README.md`; do not read
all of `docs/graph/spec/` or all of `GraphBuilder.F90` and its submodules.

Authority if the skill disagrees: (1) the source (`superstructure/generic/`,
`.../graph/`); (2) `openspec/specs/graph/*/spec.md`; (3)
`docs/graph/spec/*.md` (can lag); (4) the skill `graph-architecture`.
No openspec change is active and `openspec/changes/archive/` is removed:
read an archived change with
`git show graph-phase-5-archive:openspec/changes/archive/<date>-<name>/design.md`
(`git ls-tree -d graph-phase-5-archive:openspec/changes/archive/` lists
names; session narratives are in `docs/graph/history/`).
`docs/graph/ARCHITECTURE.md` is a stub mapping its old section numbers to the
skill's files.

## Generic layer work (`docs/generic/`, `superstructure/generic/` excluding `graph/`)

If your task names `OuterMetaComponent`, `StateRegistry`, `Connection`,
`ComponentSpec`/`VariableSpec`/`StateItemSpec`, `ClassAspect`/
`StateItemAspect`, `ComponentSpecParser`, `ExtensionTransform`, `vertical/`
or `GRAPH_MODE_*`, or touches `superstructure/generic/` outside `graph/`:
**load the skill `generic-layer-architecture`**
(`.opencode/skills/generic-layer-architecture/`) and read
`superstructure/generic/AGENTS.md`. `docs/generic/README.md` is the topic map;
`docs/generic/ARCHITECTURE.md` is a stub like the graph one.

## General build/test

See `.opencode/skills/mapl-build`, `.opencode/skills/mapl-testing`, and
`.opencode/skills/compiler-switching` — but prefer the commands in
`.opencode/skills/graph-architecture/references/build-and-test.md`, since the generic skills reference a
`generic3g` directory name that does not exist in this checkout and
older `module load` instructions that the `with-nag`/`with-gfortran`
wrappers replace.

## MAPL3 line agent guide and document index

**Audience:** coding agents and developers working on MAPL and on GEOS gridded components.
**Describes:** the MAPL3 line, branch `develop`; the graph layer (`superstructure/generic/graph/`, `docs/graph/`) is covered by the "Graph architecture work" section above, not by these documents.
**Verified against:** `MAPL` @ `1a5a5acf` (2026-11-06).
**Placement:** as in the GEOSgcm fixture (`components.yaml` @ `56ce4e8`, GEOSgcm `release/MAPL-v3`): key `MAPL`, checked out at `src/Shared/@MAPL`.
Other fixtures (for example GEOSadas, GEOSldas) may place this repository
elsewhere; paths inside this repository do not change.

### What this is
MAPL (Modeling Analysis and Prediction Layer) is "a foundation layer of the GEOS architecture, whose original purpose is to supplement the Earth System Modeling Framework (ESMF)" (`README.md`, first paragraph). This is the MAPL3 line: `develop` has the layered layout (`utils`, `mp_utils`, `pfio`, `infrastructure`, `superstructure`, `gridcomps`; top `CMakeLists.txt`). The directory list in `README.md` still describes the MAPL2 layout. The MAPL2-line documents are on `release/v2`.

Parent: the GEOSgcm architecture document (`../../../docs/ARCHITECTURE.md` in the fixture). Repository map: [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md); decisions: [docs/decisions.md](docs/decisions.md).

### Reading order for a GEOS component developer
1. [generic layer](docs/generic/ARCHITECTURE.md): the generic gridded component, specs, children, connections.
2. [superstructure/](superstructure/ARCHITECTURE.md), then [mapl/](mapl/ARCHITECTURE.md): the `use MAPL` umbrella.
3. [gridcomps/](gridcomps/ARCHITECTURE.md), then [cap](gridcomps/cap/ARCHITECTURE.md): driver and time loop.
4. [history](gridcomps/history/ARCHITECTURE.md), [extdata](gridcomps/extdata/ARCHITECTURE.md): output and input.
5. [infrastructure/](infrastructure/ARCHITECTURE.md), [geom](infrastructure/geom/ARCHITECTURE.md).

### Documents
- Repository: [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md), [docs/decisions.md](docs/decisions.md), [MAPL_Public_API.md](MAPL_Public_API.md).
- Superstructure: [superstructure/ARCHITECTURE.md](superstructure/ARCHITECTURE.md); generic layer: [docs/generic/README.md](docs/generic/README.md), [docs/generic/ARCHITECTURE.md](docs/generic/ARCHITECTURE.md) (a stub; the content is in the skill `generic-layer-architecture`), and the scoped agent guide `superstructure/generic/AGENTS.md`.
- Infrastructure: [infrastructure/ARCHITECTURE.md](infrastructure/ARCHITECTURE.md), [infrastructure/geom/ARCHITECTURE.md](infrastructure/geom/ARCHITECTURE.md).
- Gridcomps: [gridcomps/ARCHITECTURE.md](gridcomps/ARCHITECTURE.md), [cap](gridcomps/cap/ARCHITECTURE.md), [history](gridcomps/history/ARCHITECTURE.md), [extdata](gridcomps/extdata/ARCHITECTURE.md).
- Libraries: [base/](base/ARCHITECTURE.md), [pfio/](pfio/ARCHITECTURE.md), [utils/](utils/ARCHITECTURE.md), [mp_utils/](mp_utils/ARCHITECTURE.md), [mapl/](mapl/ARCHITECTURE.md).
- MAPL3 guides: [diffs-from-mapl2](docs/mapl3/diffs-from-mapl2.md), [api-changes](docs/mapl3/api-changes.md), [gridcomp-template](docs/mapl3/gridcomp-template.md), [vertical-alignment](docs/mapl3/vertical-alignment.md), [field_dictionary_developer](docs/mapl3/field_dictionary_developer.md), [configurable-callback](docs/mapl3/configurable-callback.md).
- User guide: [docs/user_guide/README.md](docs/user_guide/README.md).
- Change proposals: `openspec/` (capability specs under `openspec/specs/`; archived changes are not in the tree, see "Graph architecture work" above).

### Rules for agents
- Note bugs in the relevant document's Observations section; do not fix them unless asked.
- Keep the documents (and the skill reference files in `.opencode/skills/`) current when you change the code they describe; update the "Verified against" line.
- The code wins over guides; note a disagreement (for example `README.md`'s directory list).
- Cite files and routines, never line numbers.
- Work inside `superstructure/generic/` follows its own `superstructure/generic/AGENTS.md`; work on the graph layer follows "Graph architecture work" above, the skill `graph-architecture` and `docs/graph/`.
- Markdown links stay inside this repository (CI runs a link checker, `.github/workflows/markup-link-checker.yml`).

### Build and test facts
- CMake project `MAPL` 3.0.0; needs ESMF 9.0.0 or newer (`ESMA_ESMF_MIN_VERSION` in the top `CMakeLists.txt`), gFTL, gFTL-shared, pFlogger, and fArgParse (option `BUILD_WITH_FARGPARSE`, default ON).
- Options: `BUILD_WITH_FARGPARSE` (adds `docs/`, `benchmarks/`, and test frameworks needing it), `BUILD_WITH_PFLOGGER` (default ON; OFF builds `pflogger_stub/`).
- Unit tests are pFUnit tests in `<dir>/tests/`, `EXCLUDE_FROM_ALL`, added when `PFUNIT_FOUND`. Ctest label `ESSENTIAL` marks the subset the dashboard script (`CTestDashboard.cmake`) runs; `COMP_TESTS_BIG` marks large component tests (`tests/MAPL3G_Component_Testing_Framework/CMakeLists.txt`); `PERFORMANCE` marks the `pFIO_tests_*` tests (`pfio/tests/CMakeLists.txt`).
