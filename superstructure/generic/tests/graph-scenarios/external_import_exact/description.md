# external_import_exact

The root declares import `T` (m), which outside code writes, and its child
declares the same import. No component provides it, so the graph connects the
child's import to the root's: both are one Field. Exercised by
`Test_GraphBuilder_ExternalEndToEnd.pf`, not by `Test_Scenarios.pf`.
