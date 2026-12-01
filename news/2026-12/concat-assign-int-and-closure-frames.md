# Non-literal `~=` appends stay in place, and closures stop forcing env mirrors

`$s ~= $i` with an `Int` on the right no longer leaves `ConcatAssignLocal`'s
in-place path: the integer's decimal text is appended to the slot's buffer,
formatted by the same `IntDecimal` that `infix:<~>` uses. Before, the general
path read the slot onto the stack first, so the append became a strand list,
and the next in-place append flattened it again: an O(n) copy per iteration. A
loop of `$s ~= $i; $s ~= $sep; $s ~= "<$i>"` was quadratic (0.54 s for 40,000
iterations) and is now linear (0.015 s).

A routine (a `sub` or `method` body) with a closure literal anywhere in it
(`$s.substr(*-16)`, `{ 1 }`, `-> $x { ... }`) also stopped mirroring every
store and parameter into the env. `CompiledCode::mirrors_all_params` used to
treat any stashed body as one that runs by name. A closure literal with a
compiled body reads the routine's locals through its upvalues, so now only a
stashed body that really runs by name (a `gather`, a phaser, a declaration)
forces the mirror. Non-routine chunks (a mainline, a role body, whose lexicals
are read back from the env) keep mirroring as before. Such a routine also gets
`~=`'s in-place append back.

`string-concat-mixed@section` (the new benchmark) went from ~25 ms to ~3.3 ms
locally (rakudo ~30 ms, Raku++ ~1.0 ms). See #19751.
