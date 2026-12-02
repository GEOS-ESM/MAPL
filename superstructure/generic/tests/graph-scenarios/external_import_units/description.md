# external_import_units

As `external_import_exact`, but the child's import `T` is in km while the root's
is in m, so the graph interposes a units conversion. The conversion runs again
only after the root's import is marked as updated. Exercised by
`Test_GraphBuilder_ExternalEndToEnd.pf`, not by `Test_Scenarios.pf`.
