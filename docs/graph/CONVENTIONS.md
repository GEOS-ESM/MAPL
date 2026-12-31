# Graph-layer conventions

Rules for anyone (human or agent) editing `superstructure/generic/graph/`
and `superstructure/generic/GraphBuilder*.F90`. Where this file and
`docs/graph/history/separation-of-concerns.md` disagree, this file wins
once it exists. Root `AGENTS.md` carries the build/test procedure.

## 1. Source comments

- Comments explain **why**: a non-obvious constraint, an ordering
  requirement, a must-not-mutate rule, a compiler workaround. Not
  *what* the code does, and not *when* or *by whom* it was added.
- One to two lines per comment. A compiler-workaround comment is one
  line naming the compiler and symptom.
- Do not put `openspec/changes/...` paths, task or decision numbers
  (`task 6.8`, `design.md D3`), or change history ("previously",
  "now-removed", "Phase N added", "moved here verbatim") in source. Put
  the change name in the commit message. Git history keeps the rest.
- A spec reference is allowed only as a stable requirement ID that
  exists under `openspec/specs/` (for example `REQ-CG-002`), never as a
  change path.
- Module header comments state what the module is for and its layering
  constraints, not how it came to exist.
- Existing violations are being removed (plan task A4). Do not copy
  their style and do not add to them.

## 1a. Line length

- New or touched source and test lines stay within 80 characters.
- Up to 120 is acceptable only for a compelling reason, for example an
  `_ASSERT` with a long message string.
- Rewrap existing longer lines that you touch; leave untouched ones.
- Source comments are at most 2 lines, 80 columns.

## 2. Layering

- `ComponentGraph`, `DependencyNetwork`, `GraphNode*`, `GraphStateItem`
  and everything else under `graph/` must not depend on
  `OuterMetaComponent`, `StateRegistry`, or any component-hierarchy
  implementation type (REQ-CG-002).
- `GraphBuilder*` is the only layer allowed to depend on both the graph
  core and `OuterMetaComponent`/`StateRegistry`.

## 3. Duplicate, do not delegate

The end state is: Aspects replaced by Characteristics, legacy
`ExtensionTransform` subclasses replaced by graph `Transform`
subclasses, and `registry/` deleted. Until then graph code must not call
into `specs/*Aspect`, `registry/`, or legacy `transforms/`. A
near-duplicate of the legacy logic in the graph layer is acceptable and
expected; a call into the legacy layer is not. (Phases 7a/7b/7c are the
precedent: `ItemShapeCharacteristic`, `ExpressionTransform`, wildcard
fan-in are independent reimplementations.)

## 4. GraphBuilder is characteristic-agnostic

`GraphBuilder.F90` and its submodules name no `*_CHARACTERISTIC_KIND`
constant and no concrete `*Characteristic` type (plan decision D6);
characteristic-specific behavior belongs in the characteristic. The base
class `StateItemCharacteristic`, `StateItemCharacteristicMap` and
`StateItemCharacteristicKind` are fine. Check:
`grep -nE '_CHARACTERISTIC_KIND|[A-Za-z]+Characteristic\b' GraphBuilder*.F90`
must show only those base names. Do not add new references.

## 5. Fortran and compiler pitfalls

- **`public ::` for submodule helpers.** A plain procedure defined in
  `GraphBuilder.F90` and called from a submodule needs an explicit
  `public ::`. NAG accepts a missing one; gfortran fails at link
  (`Undefined symbols`). Always build both compilers.
- **gFTL containers: pointer access, not copies.** Prefer
  `container%at(k)` / iterator pointers over assigning a populated
  container, because deep defined-assignment can break compilers. Treat
  problems as exceptional; do not add speculative workarounds.
- Fix issues as needed rather than adding speculative completeness (for
  example, extend `MAPL_StateSet` when a task needs it, not before).
- **Long `_ASSERT`/`_FAIL` messages.** Build the message in a local
  `character(:), allocatable` variable first. A macro argument cannot be
  split across lines: gfortran's preprocessor does not accept `&`
  continuation inside a macro argument list, and a split without `&`
  fails under NAG.
- **pflogger `%a` substitution** is unreliable under gfortran for
  allocatable-character actuals; pre-concatenate the string.
- **gFTL iteration:** `iter = c%ftn_begin()`, and call `iter%next()` at
  the *top* of the loop body before first use.
- Error handling uses the MAPL macros (`_RC`, `_ASSERT`, `_FAIL`,
  `_RETURN`, `_VERIFY`); see `.opencode/skills/mapl-error-handling`.
- Mutate through named accessors, not raw component access, even inside
  the same file family.
- **Prefer a constructor that cannot fail.** A structure-constructor
  overload (`interface TypeName ... end interface`) should not validate
  its arguments; put validation in a separate `make_TypeName(..., rc)`
  factory instead, so building a value and checking it are not
  conflated. Preferred style, not an absolute rule. Whichever form is
  used, the function result **must be defined on every branch**,
  including every early `_ASSERT`/`_FAIL` return -- critical for an
  allocatable result or an allocatable component, which must not be left
  unallocated on a failure path.

## 5a. Info access

Graph code (`graph/`, `GraphBuilder*.F90`) never calls `ESMF_Info*`,
`MAPL_Info*`, `FieldInfo*` or `FieldBundleInfo*`. It reads and writes
framework-managed Info only through `MAPL_FieldSet/Get`,
`MAPL_FieldBundleSet/Get` and `MAPL_StateSet/Get`; key
strings live in `utils/MAPL_ESMF_InfoKeys.F90` and the infrastructure Info
modules. Not enforced by a test; fix violations when noticed. A
missing setter argument is added to the setter, not worked around with raw
Info.
Production code and `graph/tests/` stay facade-only. Tests under
`superstructure/generic/tests/` are exempt: they may read framework Info
read-only through a helper with exported key constants.

## 5b. Configuration and copies

- No environment-variable configuration in production code. Add a key
  under `mapl:` in the framework configuration instead.
- Do not copy by value, in a function result or an assignment, a type
  that holds a gFTL container. Use a subroutine with an `intent(out)`
  argument.

## 5c. Extending the public API

- Prefer overloading an existing MAPL generic name (`MAPL_FieldGet`,
  `MAPL_StateGet`, ...) over inventing a new procedure name, when the
  compilers accept the overload.

## 6. Tests

- `ctest -L ESSENTIAL` must be green on NAG 7.2.41 and on gfortran
  before every commit. NAG must be exactly 7.2.41: newer NAG releases
  have a compiler bug that breaks MAPL. Every local compiler
  verification build is Debug, on every compiler.
- Do not add a permanent grep/lint-style test for a "must not contain"
  rule unless the risk is subtle and likely to regress; check such a
  rule once as part of the work and rely on review afterwards.
- Pending or expected-fail work is gated by an explicit toggle, never by
  a red test.
- A `build_transform` with no Transform for a pair yet (a stub axis, or
  an unsupported pairing) sets `outcome = BUILD_TRANSFORM_UNSUPPORTED` and
  leaves `transformer` unallocated. `rc` stays `_SUCCESS` and nothing is
  raised, so a test that provokes such a mismatch asserts
  `outcome == BUILD_TRANSFORM_UNSUPPORTED` (or the
  `unsupported_characteristics` entry) and needs no
  `@assertExceptionRaised`. Reserve `_FAIL` for genuine errors.
- A pair that can never connect sets
  `outcome = BUILD_TRANSFORM_INCOMPATIBLE` instead. The criterion is one
  general rule: legacy rejects every mismatch of two non-mirror values of
  that kind, and no reachable case converts data (so no Transform will ever
  exist). It applies to HorizontalDimsSpec (GEOM vs NONE), the pairs the
  ItemShape matrix rejects, and Attributes, UngriddedDims, Conservation
  and Normalization. VerticalGrid too, for two Basic grids of different
  level counts. QuantityType too, except a basis-only mismatch (same
  quantity type, two real bases), which is unsupported because a
  conversion can exist. A kind or pairing whose Transform is merely not
  built yet (VerticalStagger; VerticalGrid for a model grid or an item class
  other than FIELD and VECTOR; VerticalOrientation for an item class other
  than FIELD and VECTOR; Geometry for an id-only
  pair or an item other than FIELD, VECTOR and BRACKET; ItemShape's
  VECTORBRACKET to VECTOR) stays unsupported. So does
  StandardName, because it fails the test: legacy permissive
  `ValidationMode` (the default) connects a mismatch with a warning and the
  export's name wins; only strict mode rejects it. Its graph behavior
  is task B3-StandardNameValidation. Incompatible also raises
  nothing and leaves `transformer` unallocated. `ExtensionResolution`
  returns it through `conflict`, naming the kind and both
  `get_signature()` values, and `GraphBuilder` collects it in
  `connection_conflicts`, separate from `unsupported_characteristics`.
  A test asserts `BUILD_TRANSFORM_INCOMPATIBLE` or the `connection_conflicts`
  entry and needs no `@assertExceptionRaised`. Descriptor status conflicts
  (`resolve_descriptors`) still go to `unsupported_characteristics`.
- Under pFUnit, a failing `_ASSERT`/`_FAIL` records its message as an
  exception. Each enclosing `_RC`/`_VERIFY` it passes through adds its
  location to that exception's traceback (pFUnit `propagate`) rather than
  recording a new exception. A test must consume the exception with one
  `@assertExceptionRaised` (exact text) or `@assertExceptionMatches`
  (regex), or it fails even when `rc` is right. Checking `rc` with
  `@assertEqual` does not consume it. A nonzero rc that no `_ASSERT` raised
  (for example ESMF's) becomes one exception, `status=<rc>`, at the first
  `_VERIFY`.
  This holds for the generic suites (`superstructure/generic/tests/`). The
  graph suite (`MAPL.generic.graph`, `graph/tests/`) never uses
  `@assertExceptionRaised`, because it installs no exception handler: its tests check
  `status /= 0` (or the reported entry) instead.
- Never call a failure "pre-existing" without reproducing it on a clean
  baseline: a temporary `git worktree` of `HEAD`, removed afterward.
  Reverting only your own newest file proves nothing about the rest of
  your diff.
- Negative-path tests that log expected warnings belong in the `quiet`
  suite (`MAPL.generic.components.quiet`, run at `--level ERROR`).
- Check each legacy `*Aspect%can_connect_to`/`matches` for a
  `ValidationMode` gate before co-mismatching axes in a new scenario:
  `UngriddedDimsAspect` rejects unconditionally, `StandardNameAspect`
  only under strict mode, and legacy runs alongside the graph path in
  every `graph_mode()`.

## 7. Commits and workflow

- The body contains both `ctest -L ESSENTIAL` summary lines (NAG and
  gfortran).
- Commit only locally. Never push; never rewrite commits that are not
  your task's. Do not commit files you did not create.
- Build and test each commit with gfortran and ifx; NAG runs from a
  clean sandbox.
- On an ICE, a nondeterministic segfault, or a gFTL copy crash: stop and
  report. Do not invent workarounds.

## 7a. CHANGELOG.md entries

- End every entry with its PR number in the form `(#N)`, before the final
  period. Add it in a follow-up commit once the PR is open, or before the
  merge; an entry without it is incomplete.
- Keep the entry to one or two plain sentences by default; longer is fine
  when search keywords warrant it. Name the user-visible keys, options,
  procedures and error behaviors a reader would search for. The full detail
  belongs in the PR description, not in `CHANGELOG.md`.
- Do not put design rationale, test lists or file-by-file accounting in an
  entry.

## 8. Documentation upkeep

- The skill `graph-architecture` (`.opencode/skills/graph-architecture/`)
  describes the current tree only; `docs/graph/ARCHITECTURE.md` is a stub that
  maps old section numbers to it. Put
  session narratives and per-change accounting in `docs/graph/history/`.
- If a doc and the source disagree, trust the source and fix the doc in
  the same change.
- Terminology: see `docs/graph/GLOSSARY.md` for the legacy-to-graph
  mapping.
