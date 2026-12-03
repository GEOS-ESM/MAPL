# ExtData Derived expression on bracket inputs

Component A is shaped like ExtData (`ProtoExtDataBracketGridComp`,
entry `setservices_derived_`): two BRACKET exports `E1_ED` and `E2_ED`
(members 1 and 2) and an EXPRESSION export `E3_ED` = `E1_ED+E2_ED`, declared
with units `<unknown>` as ExtData's `Derived` rules are. B imports `E3_ED` on
the same grid (12x13), so no regrid is involved. Expected value: 3.

Registry mode passes (value 3); ESSENTIAL runs it there. The row is not
graph ready, so only the PENDING run (graph and both modes) executes it
besides.

- Graph mode is pending and fails in the legacy connect, which still runs
  under graph-owned user states (`ExpressionClassAspect`, "unsupported aspect
  type; must be FieldClassAspect"). The graph also refuses a non-Field
  expression input (`unsupported_item_class:BRACKET` in
  `build_expression_evaluation`).
- Both mode passes through the legacy path while the graph logs that same
  refusal. A green both-mode result is therefore not evidence of graph
  progress.

See the `extdata_derived` row of `docs/graph/scenario-parity.md`.
