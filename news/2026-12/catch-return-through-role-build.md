# A CATCH's return passes through a role's BUILD

Since a nested VM run keeps the outer `CATCH` handlers (ADR-19969), a handler runs at the throw site even when the exception comes from a role's `submethod BUILD` run by `does`. Its `return` then has to travel out through the submethod runner. That runner took any `return` for the submethod's own and swallowed it, so the routine with the `CATCH` carried on: `sub f { $a does R; "ok"; CATCH { return "caught" } }` returned `Nil`, and a `CATCH` in an inner block fell through to the statements after the block.

The runner now lets a `return` that a `CATCH` raised pass through to that handler's routine. A submethod's own `return` still ends the submethod. Grid's `has-subgrid` answers `False` again for an index list that is not a subgrid, and its test suite passes as on rakudo (#20090).
