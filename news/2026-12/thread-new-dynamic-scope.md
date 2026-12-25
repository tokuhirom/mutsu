# A thread and a cued task have a dynamic scope of their own

`my $*A = 7; Thread.start({ say $*A // "none" })` printed `7`. The code of a
`Thread` and the code given to `$*SCHEDULER.cue` no longer see the `my $*A` of the
code that made them, as in rakudo. A `start` block still does. (#24166)

`Thread.new(code => $c)` also runs a block that is held in a variable; it failed
with "Callable expected".
