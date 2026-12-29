# Rules of the MAPL3 graph architecture

**Purpose.**
These are the rules a design or a PR must not break, each with the reason and where it is checked.
They are not a description of the code; for that see the skills `graph-architecture` and `generic-layer-architecture` and `docs/graph/README.md`.
If you propose something that touches a rule, say so in the issue and ask Tom first.
Changing a rule needs the owner's approval; a teammate who says they have it (possibly through a back channel) is trusted.
If a rule has no reason that you can identify, ask: either the reason belongs on this page, or the rule should go.

**How to read it.**
Where a rule says "today" it describes the code; where it says "target" it is a decision the code does not yet meet.
Rules marked "transition" end when legacy is retired (rule 3).
The numbers A1-A25 refer to the owner decisions of the archived design (`git show graph-phase-5-archive:openspec/changes/archive/2026-11-11-characteristic-separation-of-concerns/design.md`, section "Owner decisions").
The term "item shape" is used here as in the code, until the rename issue [#5605](https://github.com/GEOS-ESM/MAPL/issues/5605) is decided.
Every rule was checked against the source when the page was written; the rules about code behavior say what the code does today.

## 1. Transition rules (what keeps GEOS working)

1. **Graph mode is off by default and legacy behavior is zero-diff.**
   `graph_mode: graph` is a runtime setting in the MAPL configuration (`mapl:` section).
   The default (`registry`) is the legacy path: user States are filled only by legacy.
   Graph validation still runs in `registry`, and a bad callback or expression can stop a registry run.
   - *Why:* GEOS and other clients must build and run unchanged while graph mode is incomplete.
   - *Check:* `ctest -L REGRESSION`, the per-component harnesses that compare MAPL3 with MAPL2 results captured from GEOS runs.
     They are deliberately not in `ESSENTIAL`, because the comparison data exists only in some environments (Discover, the CI ifx jobs, bucy for the standalone cases).
     A graph PR is therefore not zero-diff-checked until someone has run `REGRESSION` with the data.
   - *Also:* the `ESSENTIAL` scenarios run in all three modes.
   - *Note:* legacy was deliberately changed once (A22, `dims: z`), so "zero-diff" means no *unintended* change.
2. **GEOS code and YAML must work in both modes.**
   This holds for every GEOS-facing change (owner decision, 2026-12-10), not only for items the graph newly handles; otherwise GEOS would have to be changed twice.
   A feature that makes a component behave differently depending on the mode is a cost; avoid it.
   Example: AERO States are filled by user code in legacy mode, so the graph carries them as opaque pass-through now; AERO States (STATE and FIELDBUNDLE) are carried as opaque pass-through ([#5613](https://github.com/GEOS-ESM/MAPL/issues/5613)).
   Callbacks are the exception by design (rule 21): they exist only in graph mode.
   - *Why:* avoid unnecessary and repeated code changes in external repositories.
3. **Nothing legacy is disabled or deleted until the graph work is on `develop` and client code (GEOSgcm, GEOShs, ...) builds and passes its tests in graph mode.**
   Then `registry` mode, the legacy connect layer and the differences table go.
   - *Why:* the safety net is the old path.
4. **No legacy-behaviour fixes as a side effect of graph work.**
   If the graph design differs from legacy, the graph follows the design and the difference is recorded in `docs/graph/scenario-parity.md` ("Legacy and graph behavior differences").
   That table is the checklist for switching legacy off.
   A legacy fix is a separate, owner-approved task.
   - *Why:* keeps the A/B comparison honest.
5. **Graph failures must not pass silently.**
   *Today:* nearly every graph step (advertise, connect, populate, geometry, every freeze step) only logs "continuing without graph representation", in all three modes.
   Callback wiring, expression problems, re-export and callback realization are already fatal, in all three modes.
   *Target (owner, 2026-12-10):* in `graph` mode connect and freeze failures are fatal; `registry` and `both` stay warnings.
   Until the target is met, every graph run must be checked by scanning the log for refusals.
   - *Why:* a "passing" run with graph refusals in the log is the main way to be fooled.
   - *Follow-up:* an issue to make connect and freeze failures fatal in `graph` mode (to be written after #5594 merges).

6. **Callbacks work on one grid today; the target is different grids.**
   *Today:* a callback works in place on the Handler's Fields when the units agree; when the contract states a concrete unit and the member is in another unit that converts, the Invoker gets its own converted copy through the forward and put networks of rule 15 (units only).
   A geometry difference between the Invoker and the Handler's Fields is a named, fatal error, never a silent wrong answer.
   So is a unit difference that cannot be converted (an undeclared or `$` placeholder unit is not compared).
   *Target (owner, 2026-12-10):* callbacks work across grids; this limit is a gap, not a rule.
   The design for cross-grid callbacks (does the Handler receive the converted value, or hand back a difference) is still to be written.
   - *Kept when cross-grid arrives:* a mismatch the framework cannot convert stays a named error.
   - *Note:* the "strict regrid-method rule" of earlier discussions is the ordinary-connection rule (both sides declaring a regrid method is an error even when equal; owner kept it, 2026-11-30). It starts to matter with cross-grid callbacks.

7. **Graph work lands on `develop`, in small PRs, with graph mode off by default.**
   Until PR [#5594](https://github.com/GEOS-ESM/MAPL/pull/5594) merges, the graph work so far sits on an integration branch (`feature/#5286-graph-phase-6`).
   After it merges that branch is gone, and every graph PR is an ordinary PR onto `develop`.
   - *Why:* graph mode is a feature of MAPL; the default path must stay legacy while the feature is incomplete.
   - *This rule ends* when legacy is retired (rule 3).

## 2. Structure rules

8. **Layering.**
   `ComponentGraph`, `DependencyNetwork`, `GraphNode*`, `GraphStateItem` and the rest of `graph/` never depend on `OuterMetaComponent`, `StateRegistry` or any component-hierarchy type.
   `GraphBuilder*` is the only layer that sees both the graph and `StateRegistry`.
   `GriddedComponentDriver` may be used by the graph's invoker code (owner decision, 2026-12-10), unless that creates a circular dependency.
   - *Check:* review (REQ-CG-002).
   - *Doc fix needed:* `graph-builder.md` and `hierarchy-and-component-graph.md` still list `GriddedComponentDriver` as forbidden.
9. **Duplicate, do not delegate.**
   Graph code never calls into the legacy `specs/*Aspect`, `registry/` or `transforms/`.
   A near-copy in the graph layer is fine.
   - *Why:* the end state deletes the legacy layer; any call into it would block that.
10. **GraphBuilder is characteristic-agnostic.**
   `GraphBuilder*.F90` names no `*_CHARACTERISTIC_KIND` and no concrete `*Characteristic` type.
   Behavior specific to one characteristic lives in that characteristic.
   - *Why:* adding a characteristic should touch only its own class, its factory and the ordering list.
   - *Check:* a one-off grep (CONVENTIONS section 4) and review.
11. **The descriptor is the single source of truth for description.**
   `GraphStateItem` is an ESMF handle only; a `StateItemDescriptor` holds a map of characteristics; `StateItemNode` owns both.
   A State or bundle item says only what kind of container it is (its item shape).
   Geometry, units and typekind belong to the Fields inside it.
12. **One generic status model.**
    Every characteristic has a status: `SPECIFIED`, `MIRRORED`, `UNCHECKED` or (transiently) `DEFERRED`.
    (The code also has `INVALID`, for programming errors.)
    Subclass comparison and transform building run only when both sides are `SPECIFIED`.
    On an export or internal, an undeclared value is `DEFERRED`; on an import it is `UNCHECKED` (A12).
    - *Mirrors.* An export may not take its value from its consumer.
      The exceptions are five listed cases for expression results (an `E1 + E2` item takes geometry, vertical grid, stagger, orientation and typekind from whoever consumes it).
      Adding a case needs a demonstrated use first (A1).
    - *Where a mirror is allowed:* only on an IMPORT or an EXPRESSION export.
      EXPRESSION is export-only, BRACKET and VECTORBRACKET are never imports, WILDCARD is import-only (A21).
13. **A characteristic can be marked "the component that creates the data will fill this in".**
    Example: `vertical_dim_spec: deferred`, `vertical_grid: deferred`, `vertical_alignment: deferred`, `ungridded_dims: deferred`.
    Such an entry is never filled from a component-wide default grid or geometry; it waits until the component that creates the data (for ExtData, the file read) has filled it in, and the graph reads the value back.
    The marker is allowed on plain exports and internals.
    Imports and expression exports may not have any such marker.
    A concrete conflict between two values is an error.
    - *Today:* the marker is the status `DELEGATED`
      (`CHARACTERISTIC_STATUS_DELEGATED`); it replaced the flag
      `waits_for_provider`.
      Only a value harvested from the created item fills it, never a default.
14. **Graph code reaches ESMF Info only through the MAPL setters and getters** (`MAPL_FieldSet/Get`, `MAPL_FieldBundleSet/Get`, `MAPL_StateSet/Get`).
    Info keys must match legacy so History and user code are unaffected.
    If a setter lacks an argument, add it to the setter.
    - *Today:* broken in places. Raw `ESMF_Info*` calls are in `ExtensionMaterialization.F90`, `BundleMemberSupport.F90` and (borderline) `GeometryCharacteristic.F90`; `MAPL_Info*` calls are throughout the callback code and in four graph test files.
    - *Decision (owner, 2026-12-10):* fix the call sites unless that is burdensome. It is to be sized first (callback keys may need new setters).
    - *Test code may violate this rule* (owner decision, 2026-12-10); only production code is in scope. `CONVENTIONS.md` section 5a, which says `graph/tests/` stays facade-only, needs that change.
15. **One forward network per hierarchy**, owned by `HierarchyGraph`; every data-carrying edge goes into it.
    A `StateItemNode` has at most one producer in the forward network, enforced when the edge is added.
    A write-back network is created for each inout pairing (a borrower that writes back into its owner); an ordinary pull never follows it.
    A callback may have a **put network**: one per (Invoker import, matched Handler State), created at connect and pulled by MAPL inside `execute`.
    The put network is a write-back network of its own; its chain is private to that Invoker and starts at the Invoker's own item.
    At `execute`, per converted argument: for each `in`/`inout` argument MAPL advances the Invoker item's revision and pulls the owner's item through the put network; then the Handler's procedure runs once; then for each `out`/`inout` argument MAPL advances the owner item's revision and pulls the Invoker's item through the forward network.
    The one-producer rule is per network: a put-network edge into the owner's item is legal even when that item has a forward producer.
    Each pull walks exactly one network, so the two writes never fire in the same pull.
    - *Today:* built for units only. A put chain is built only for an argument some method declares `in` or `inout`. Without a conversion a callback works in place on the Handler's State and creates no write-back network.
16. **Freeze is one hierarchy-wide call.**
    At the end of initialize the topology of the graph is "frozen"; attempts to alter it are flagged as errors.
    At that time checks are made that the graph is sufficient for the run methods.
    Freeze checks every item for conflicts, and checks unresolved (`DEFERRED`) characteristics on every import, every internal, and every export that some connection consumes.
    An export nobody subscribes to is not checked for unresolved characteristics.
    History collections count as consumers (they connect through imports).
    An export read only by direct State access, for example by Cap or user code, is not a consumer.
    **TBD:** NUOPC use cases may require refinement of this rule as exports flow beyond the hierarchy.
17. **Hierarchy storage is keyed by `HierarchyId`**, never threaded as pointers or held in a bare singleton.
    `NodeId` is valid hierarchy-wide; pointers from `get_hierarchy_resources` are used within one routine and not stored.
18. **Extension order belongs to the item shape.**
    When two items differ in several characteristics, the item shape of the export says in which order they are reconciled.
    Today a bracket regrids, then interpolates in time.
    A goal geometry that is time-dependent is not handled yet.
    Characteristics the item shape does not list are appended in alphabetical order of name, so the order is deterministic.
    - *Naming:* "item shape" is to be renamed ([#5605](https://github.com/GEOS-ESM/MAPL/issues/5605)); this page changes with that PR.

## 3. Always true (not specific to the transition)

19. **A mismatch is an error, not a silent conversion, unless a Transform exists.**
    A pair of items that cannot connect without data conversion is reported with a named message (a connection conflict), not guessed.
    Where a Transform does not exist yet the result is "unsupported", also reported.
    Exceptions the validation mode allows: for example a StandardName mismatch in permissive mode connects with a warning, and a QuantityType nobody supplied falls back to `UNCHECKED`.
    - *Check:* the two outcomes `BUILD_TRANSFORM_UNSUPPORTED` and `BUILD_TRANSFORM_INCOMPATIBLE`; `docs/graph/rules-review.md`.
## 4. Callback rules

20. **A callback runs under a written contract that MAPL checks.**
    Contracts live in a separate registration file (`callback_interfaces.yaml`), owned by the experts who define the callbacks, not by the people who own the field entries.
    Today the file is read from the current directory; issue [#5600](https://github.com/GEOS-ESM/MAPL/issues/5600) makes the path configurable.
    The plan is for the definitive contracts to live in the GEOS_FieldDictionary repository.
21. **Wiring is by the graph alone.**
    The legacy connect layer does nothing for a callback declaration.
    In `registry` and `both` mode callbacks are still validated and a bad configuration is fatal, but no callback State exists, so a correct callback does nothing.
    That is why AERO cannot move to callbacks until legacy goes (and why rule 2 has this exception).
22. **A method the contract declares must be attached, or the call fails.**
    The Invoker always calls `execute` for every method in the contract.
    MAPL attaches `MAPL_NOT_IMPLEMENTED_METHOD` to every declared method before any Handler code runs, and a Handler's own attach replaces it.
    A declared method with no implementation therefore fails at the call, with an error naming the State and the method.
    Whether a Handler has work to do in a method is the Handler author's knowledge, not the contract's.
    A Handler with no work in a method (for example a `get` or `put` hook when Invoker and Handler share storage) attaches the MAPL-supplied procedure `MAPL_NOOP_METHOD`.
    The Invoker still calls the method; "no work" describes the Handler's share only.
    - *Decision (owner, 2026-12-10; refined 2026-12-29):* fail at the call on a declared method nobody implemented; the framework supplies the failing default, and a Handler with no work attaches `MAPL_NOOP_METHOD`.
    - *Why:* a forgotten attach or a misspelled label must not pass silently.
23. **A callback never ties the run to a component order the user does not control.**
    Components run in user-controlled order.
    If components ever run concurrently, a fence ordering callbacks to the same component will be required (recorded in `callbacks.md`).

## 5. Process and language rules

24. **A function with an allocatable result allocates it on every path.**
    This is a Fortran language requirement, not a style rule.
    It only bites on failure paths, where an unallocated result gives very confusing errors, and both AI agents and expert humans often miss it.
    Allocate at the top of the function, or use a subroutine with `intent(out)`.
    - *Check:* review; the compilers do not warn.

## 6. Wiring and configuration rules

25. **Component names are unique across the hierarchy.**
    - *Why:* a qualified path such as `GCS/PHYS/TURB` must name exactly one component, or a connection or wildcard could attach to the wrong one.
26. **A connection endpoint never resolves upward past the declaring component.**
    - *Why:* a component declares its own connections; a child must not reach into its parent's or a sibling's scope unless the parent says so.
27. **A pair that cannot connect has two outcomes, and neither raises.**
    `UNSUPPORTED` means no Transform exists yet; `INCOMPATIBLE` means the pair can never connect (A23).
    `_FAIL` is for genuine errors only.
    - *Why:* one bad connection must not abort the wiring of the others, and the log must tell "not built yet" from "never possible".
28. **One validation-mode surface.**
    The `field_dictionary:` keys `validation_mode`, `require_standard_name`, `require_quantity_type` and `suppress_field_name_warnings` are read only through `graph/ValidationPolicy.F90` (A25).
    - *Why:* different parts of the graph must not apply different strictness to the same mismatch.
29. **The three graph-mode settings are set together, from one value, when a hierarchy is created, and each hierarchy keeps its own.**
    They are the mode, whether the graph owns the user States, and whether extensions are materialized. `mapl: graph_mode:` gives the default for new hierarchies; a root component's own `graph_mode` hconfig key overrides it for its hierarchy; a child may not name a different mode (`mapl_GraphModeConfig_mod`, `HierarchyResources`). Only tests change one setting alone, through process-wide overrides that win over every hierarchy.
    - *Why:* a half-set combination is a state nobody tests; the scenario tests set them one at a time on purpose, and production never should.

Already in rule 15: a write-back (or put-network) edge into an item and that item's forward producer are in different networks, and each pull walks exactly one network (inout items: the borrower's data returns to its owner after a method has modified it).

Not a rule but a goal that the design must keep open (A10): the geometry of an item may change at run time, for example a History sampler whose geometry follows a satellite trajectory.
A design that assumes geometry is fixed after initialization would close that off.

## 7. What is not a rule

These were open or deliberately left to the implementer; do not treat them as decided: how SERVICE is implemented (only that it is limited, isolated and retirable, with no transforms); the name of the callback-file configuration key; ungridded split for bins (DU/SS); `FIELDBUNDLE` handling beyond opaque pass-through; the physical-constants profile design (#5593).

## Work this page implies

- Fatal connect and freeze failures in `graph` mode (rule 5): issue to be written.
- Info call sites in graph code (rule 14).
- A distinct status for "the component that creates the data fills this in" ([#5604](https://github.com/GEOS-ESM/MAPL/issues/5604), rule 13).
- Rename of "item shape" ([#5605](https://github.com/GEOS-ESM/MAPL/issues/5605), rule 18).
- Callbacks across grids (rule 6).
- The overall list is tracked in [#5601](https://github.com/GEOS-ESM/MAPL/issues/5601).
