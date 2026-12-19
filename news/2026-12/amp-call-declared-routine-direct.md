# `&name(...)` on a declared routine is as fast as `name(...)`

A call written through the code variable of a routine the program declares,
such as `&g($x)` for `sub g($x) {...}`, went through the generic
code-variable call. That path built the routine's code object again on every
call and dispatched it as a value, so it skipped the call-site caches, the
light call lane and the loop kernel that a plain `g($x)` uses.

The compiler now emits `&g(...)` as the same call as `g(...)` when `g` is a
routine that this or an enclosing scope declares, no `my &g` binding,
`&g` parameter or local slot is visible there, and no `use` import set is in
scope. Names whose by-name call means something else (type coercers such as
`Int(...)`, and built-in routines like `cas`) keep the code-variable call. Both forms look up the same
lexical `&g` in Raku, so the result does not change.

A loop of one million `&g($_)` calls takes 0.004 s instead of 1.77 s (rakudo
takes 0.16 s) (#9912).
