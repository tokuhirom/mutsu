# A regression test pins `is rw` writes through an exported multi

The ecosystem ledger at `d5ab8b6d` showed String::Fields 0.0.7 failing one
of its 16 tests (#19870): after `$foo.&apply-fields($sf)` had stored a
`String::Fields` in `$foo`, a second `$foo.&apply-fields(...)` through the
module's exported `multi sub apply-fields(String::Fields:D $sf is rw, ...)`
did not write `$foo` any more. The reduced case, an `is rw` multi exported
from a module and called twice on the same variable, kept its first value
at `d5ab8b6d` and is already correct on `main` after the later ADR-19693
binder stages, where an `is rw` parameter binds the caller's slot. The new
`t/modules/import-export/exported-multi-rw-param-writeback.t` fails on the
regressed build and keeps that path from silently breaking again; the
distribution passes 16/16 again, matching rakudo.
