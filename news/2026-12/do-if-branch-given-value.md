# `do if` keeps its value when a branch holds a non-final `given`

`my @r = do if COND { given $x { ... }; A } else { B }` produced `[Any]`
whichever branch ran. The value-producing `do if` lowering refused any branch
with a `given` that was not its last statement. Its fallback then lost the
branch value. Every branch is compiled inline, so a `given` in the middle of
a branch is an ordinary sunk statement and needs no exclusion. The lowering
now accepts it.

DSL::Shared's `ToWorkflowCode` is written this way: a `given $batch` in the
parallel branch, then `@commandLines.map(...)` in the sequential one. Because
of this, three tests of `t/Commands-processing.rakutest` got an empty `CODE`
(#20754). Every DSL::Shared test file now passes under mutsu, as under raku.
