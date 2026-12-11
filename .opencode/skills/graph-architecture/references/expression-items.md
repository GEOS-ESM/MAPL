# Expression items and expression resolution

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` section 1.1 text, split from the former `characteristics-and-transforms.md` (now an index). Per-kind `Expression` characteristic row: `characteristic-details.md`.

`descriptor%get_expression`
returns the expression string; `add_expression_result_defaults` adds the
creation defaults (GEOM `horizontal_dims_spec`) for an expression result.

Expression items: the EXPRESSION export is a placeholder with no edges
and is never materialized. `graphbuilder_run_expression_hook` is the names
check only (missing name -> unresolved; nested, self-reference or empty
expression -> unsupported); `ACCEPT_TRANSFER` fails on any reported problem
in every validation mode. At connect time `resolve_one_pair` builds one
evaluation per consumer (a result `StateItemNode` plus an
`ExpressionTransform` over the referenced exports) in the connecting
graph, reused through an `EXPREVAL:` resource key. The result copies the
expression's characteristics and takes the consumer's value for each kind in
`get_consumer_adopted_kinds` (the allowlist); a `SPECIFIED` value declared
on the expression wins where `declared_wins` is true (all but `TYPE_KIND`,
so a declared typekind has no effect). The result is then resolved
against the consumer as an ordinary pair. Each input reaches the adopted
kinds through its own extension chain: precision gets real steps, other
adopted kinds are unsupported; a `DEFERRED` adopted value waits. Chains
are built before the transform, so a failing input leaves no evaluation.
`ExpressionTransform` reads every input as a Field, so an input whose declared
item type is not FIELD is reported `unsupported_item_class:<class>` at resolve
time, before any aliasing (`graphbuilder-integration.md`, "Aliasing the legacy export").
