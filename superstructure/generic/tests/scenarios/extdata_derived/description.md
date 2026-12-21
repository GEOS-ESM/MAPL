# ExtData Derived expression on bracket inputs

Component A is shaped like ExtData (`ProtoExtDataBracketGridComp`,
entry `setservices_derived_`): two BRACKET exports `E1_ED` and `E2_ED`
(members 1 and 2) and an EXPRESSION export `E3_ED` = `E1_ED+E2_ED`, declared
with units `<unknown>` as ExtData's `Derived` rules are. B imports `E3_ED` on
the same grid (12x13), so no regrid is involved. Expected value: 3.

The row is graph ready: the value is checked in registry, graph and both
modes. In graph mode each BRACKET input of the expression is first
time-interpolated to a Field by its own extension chain, and the expression
is then evaluated on those Fields (E1+E2 = interp(E1)+interp(E2)), as legacy
does. The table entry sets `graph_owns_user_states`, so the legacy connect
skips the expression extension that cannot read a bracket.

See the `extdata_derived` row of `docs/graph/scenario-parity.md`.
