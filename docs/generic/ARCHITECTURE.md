# MAPL3 Generic Layer Architecture — moved to a skill

The implementation reference for the legacy generic layer
(`superstructure/generic/` outside `graph/`) now lives in the skill
`generic-layer-architecture`, at `.opencode/skills/generic-layer-architecture/`
(`SKILL.md` plus `references/`). Agents load it with the `skill` tool (id
`generic-layer-architecture`); a human reads the files directly. This file
holds no facts: it is a map from the old section numbers to the new files, so
older citations of "ARCHITECTURE.md §2.4" and the like still resolve.
Headings in the new files keep the old section numbers.

All paths below are relative to `.opencode/skills/generic-layer-architecture/`.

| Old section | New location |
|---|---|
| Title, audience, relationship to other docs, verification statement | `SKILL.md` (head) |
| 0. What is "the generic layer," and what is out of scope | `SKILL.md` |
| 1.1 Top-level integration/entry-point files, 1.2 `OuterMetaComponent/` | `references/module-map-core.md` |
| 1.3 `registry/`, 1.4 `connection/`, 1.5 `ComponentSpecParser/` | `references/module-map-registry-connections-parser.md` |
| 1.6 `specs/`, 1.7 `transforms/`, 1.8 `vertical/` | `references/module-map-specs-transforms-vertical.md` |
| 2.1 Dependency direction, 2.2 `StateItemSpec`/`AspectMap`, 2.3 `GRAPH_MODE_*`, 2.4 Lifecycle call sites into the graph layer, 2.5 `superstructure/component/` | `references/interfaces-and-graph-seam.md` |
| 3. `CMakeLists.txt` structure, 4. Verified build and test commands (4.1 invocation, 4.2 the seven ctest targets, 4.3 correction to the generic `mapl-build`/`mapl-testing` skills) | `references/build-and-test.md` |
| 5. Previous architectural decisions, 6. Completed phases and outstanding work | `references/decisions-and-phases.md` |

Documents that stay here: `docs/generic/README.md` (topic map; its section
column uses the old numbers above). When you change code these documents
describe, update the files in the skill, not this stub.
