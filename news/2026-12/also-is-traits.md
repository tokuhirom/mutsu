# `also is TRAIT` works in routine bodies, and takes every argument form

`sub f { also is rw; ... }` applies the trait to the routine, as the header `sub f is rw { ... }` does, for subs, methods and anonymous routines, built-in and user-defined traits alike. `is rec[1, 2]` and `is rec{a => 1}` pass an array or a hash to a user's `trait_mod:<is>` from a class, role, grammar or routine, in the header or as `also is`. `also is hidden` hides a class, and a grammar whose body applies a trait stays a grammar.
