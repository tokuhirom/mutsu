# `.map` blocks that use `$_` start faster, and stores past an array's end are cheap

A `.map` whose block reads `$_`, such as `(^4).map({ @k[$_] // 0 })`, now runs
its elements as light closure calls, without first compiling and setting up a
loop for the block. Short maps gain the most.

Storing a little past the end of an untyped array (`my @p; @p[3] = 1`) is now
done in place by the fast store.

Parsing no longer classifies every core operator name at each position where a
symbolic infix may start, about 12 million instructions a run.
