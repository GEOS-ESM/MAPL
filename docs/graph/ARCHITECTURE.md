# MAPL3 Graph Architecture — moved to a skill

The implementation reference for the graph layer
(`superstructure/generic/graph/` and `superstructure/generic/GraphBuilder*.F90`)
now lives in the skill `graph-architecture`, at
`.opencode/skills/graph-architecture/` (`SKILL.md` plus `references/`).
Agents load it with the `skill` tool (id `graph-architecture`); a human reads
the files directly. This file holds no facts: it is a map from the old
section numbers to the new files, so older citations of "ARCHITECTURE.md
§2.4" and the like still resolve. Headings in the new files keep the old
section numbers.

All paths below are relative to `.opencode/skills/graph-architecture/`.

| Old section | New location |
|---|---|
| Title, audience, authority order, no-active-change note, archive recovery command | `SKILL.md` (head) |
| "Verified" stamp paragraph (per-section verification record) | `references/verification-log.md` |
| 1. Module map; 1.1 graph-neutral core: intro and file table | `references/module-table.md` |
| 1.1 test-file list | `references/build-and-test.md` |
| 1.1 Characteristics, Transforms | `references/characteristics-and-transforms.md` (an index; coverage table in `references/build-transform-coverage.md`, then the files it names) |
| 1.2 Integration layer, 1.3 Specification-to-source correspondence | `references/graphbuilder-integration.md` |
| 2.1 Layering rule, 2.2 `NodeId` scope | `SKILL.md` |
| 2.3 Import-port table vs. resource index, 2.4 Lifecycle call sites | `references/lifecycle-and-ports.md` |
| 2.5 `public ::` rule, 2.6 Resolution coverage by item class, 2.7 Aliasing the legacy export | `references/graphbuilder-integration.md` |
| 3. Known limitations | `references/known-limitations.md` |
| 4. Build and test (ctest target table) | `references/build-and-test.md` |
| 5. Architectural decisions still in force, 6. Roadmap pointer | `references/decisions.md` |

Documents that stay here and are routed to by the skill: `docs/graph/CONVENTIONS.md`,
`docs/graph/GLOSSARY.md`, `docs/graph/README.md` (topic map),
`docs/graph/adding-a-characteristic.md`, `docs/graph/callbacks.md`,
`docs/graph/scenario-parity.md`, `docs/graph/scenario-naming.md`,
`docs/graph/rules-review.md`. When you change code these documents describe,
update the files in the skill, not this stub.
