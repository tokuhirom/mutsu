# A code object's `gist`, `raku`, `callwith` and `nextwith` are method-table rows

`&f.gist`, `&f.raku`, `&f.callwith(...)` and `&f.nextwith(...)` used to be answered by name arms of the callable dispatch. They are now rows:

- `gist` and `raku` on `Routine`, and `raku` on `Block`, where Rakudo declares them.
- `callwith` and `nextwith` on `Code`, as roast calls them.

A block's `gist` is `Mu.gist`'s `raku`, as in Rakudo (ADR-11276 §9.234).
