# ExtData Derived expression on bracket inputs

Component A is shaped like ExtData (`ProtoExtDataBracketGridComp`,
entry `setservices_derived_`): two BRACKET exports `E1_ED` and `E2_ED`
(members 1 and 2) and an EXPRESSION export `E3_ED` = `E1_ED+E2_ED`, declared
with units `<unknown>` as ExtData's `Derived` rules are. B imports `E3_ED` on
the same grid (12x13), so no regrid is involved. Expected value: 3.

No mode passes today. The row is `graph_only` and not ready, so only the
PENDING run (graph mode) executes it, and it fails in the legacy connect
(`ExpressionClassAspect`, "unsupported aspect type; must be FieldClassAspect").
Hand runs with the row temporarily ready showed that registry mode fails at
run (the bracket input's extension Field has no data) and that both mode
logs the graph's refusal of a BRACKET expression input. See the
`extdata_derived` row of `docs/graph/scenario-parity.md` for the causes.
