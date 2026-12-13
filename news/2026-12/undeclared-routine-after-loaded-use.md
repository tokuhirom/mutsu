# A top-level `use` no longer hides undeclared routines

The CHECK-time undeclared-routine check used to give up on any unit with a
top-level `use` of a module, because the scan of the module's source could not
be trusted to name everything the `use` imports. So `use PrivSub; say nonexist 2`
failed only at run time with `Unknown function`, where rakudo reports
`Undeclared routine` at compile time.

The parse now loads the module (ADR-17558), and the interpreter that loaded it
knows what the `use` imports: the routines the loaded unit exports under the
`use`'s tags, the sigilless symbols (constants, enum values, types) its export
stashes give, and the keys of the maps its `sub EXPORT` returned. A top-level
`use` the parse loaded is now judged against those names, so a routine
declared nowhere, a `my sub` of the module, or a routine exported only under a
tag the `use` does not name is `Undeclared routine` before anything runs, as on
rakudo. A `use` whose module did not load at parse time still ends the check
(#21406).
