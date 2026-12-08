# Empty imports load their module during parsing

`use Module ()` and `use Module Empty` now load the module when the parser
reaches the statement. They still import no exports and do not run the module's
`sub EXPORT` hook. This completes the empty-import case of ADR-17558 §7.2.
