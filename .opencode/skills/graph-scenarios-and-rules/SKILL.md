---
name: graph-scenarios-and-rules
description: "Router to the graph-vs-legacy behavior documents in docs/graph/: scenario-parity.md (scenario table, graph_ready, PENDING, root causes), scenario-naming.md (fixture and expectations.yaml layout), rules-review.md (rules matrix of defaults, intents and per-characteristic mismatch results). Load when adding or fixing a scenario or checking whether graph mode should match legacy; read only the matching row or section."
compatibility: opencode
---

# Graph scenarios and rules: which file answers which question

This skill moves no content. The three documents stay in `docs/graph/` because
briefs, the plan and the doc-batch procedure cite them by path. All three are
large; find the row or section with `grep -n`, then `read` with an offset and
limit. Do not read a whole file.

| File | Size | Answers |
|---|---|---|
| `docs/graph/scenario-parity.md` | about 53 KB | Is scenario X `graph_ready`? Why does it fail or pass in graph and both modes? What do "ready" and "graph-produced" mean today? Where do graph and legacy behavior differ? |
| `docs/graph/scenario-naming.md` | about 8 KB | Where do fixtures under `superstructure/generic/tests/graph-scenarios/` go, how are scenarios, components, items, standard names and units named, and what goes in `description.md` and `expectations.yaml`? |
| `docs/graph/rules-review.md` | about 77 KB | What does legacy do and what does graph do for a given characteristic, shape (item class) and intent when a value is declared, undeclared, mirrored or mismatched? Which differences are decided, and which questions are open? |

## `scenario-parity.md`

- Sections: "Running the pending scenarios", "Table" (one row per scenario:
  name, ready?, graph-mode result and verified root cause), "Verified root
  causes (A1 diagnosis)" with "Hard failures" and "Masked passes",
  "What \"ready\" means today, and how much is graph-produced", "Legacy and
  graph behavior differences".
- Find a scenario: `grep -n '^| <scenario_name> ' docs/graph/scenario-parity.md`.
  Cause ids in the row (for example G1, R1) are defined under "Verified root
  causes".
- The scenarios themselves run from `superstructure/generic/tests/Test_Scenarios.pf`
  (`scenario_table()` holds the `graph_ready` flag); the ctest targets are
  `MAPL.generic.scenarios.shard0` .. `.shard5` and `MAPL.generic.scenarios.pending`
  (label `PENDING`, not ESSENTIAL); see `.opencode/skills/graph-architecture/references/build-and-test.md`.

## `scenario-naming.md`

- Numbered sections: 1 Directory layout, 2 Scenario names, 3 Component names,
  4 Item (short) names, 5 Standard names, 6 Units and values, 7
  `description.md`, 8 `expectations.yaml`, 9 Status of existing fixtures.
- Where the plan and this file disagree, this file wins (stated in its head).
- Read sections 1 and 8 before adding a fixture; the rest as the task needs.

## `rules-review.md`

- Sections: 0 (one finding that changes several seeds), 1 "Rules matrix"
  (with 1.1 mirror spellings and 1.2 shape x intent), 2 "Irregularities and
  proposed generalizations" (2.1-2.11), 3 "Owner's rules list, checked against
  source", 4 "Open questions for the owner session" (R1-R16, kept as asked),
  4a "Decisions (owner session, 2026-11-02)", 5 "Out-of-scope issues found".
- Find a characteristic's row: `grep -n '^| <Characteristic> ' docs/graph/rules-review.md`
  (for example `PhysicalUnits`, `Geometry`, `VerticalGrid`; the first match is the
  matrix row, later matches are the mirror-spelling table), then read the rows around
  it and the shape sets defined just above the matrix.
- The matrix describes the tree as reviewed (date and commit in the head), not
  necessarily today's tree; the decisions in section 4a and later landed
  follow-ups are marked there. Check a surprising row against
  `superstructure/generic/specs/VariableSpec/make_characteristics.F90` and the
  `*Characteristic.F90` classes before relying on it.

## Updating these documents

Scenario-count or `graph_ready` changes, new root causes and rule decisions are
recorded here by the task that makes the change, or by a doc batch. Skill
reference files for the architecture (`graph-architecture`) are separate;
cross-reference them by file name, do not copy text between them.
