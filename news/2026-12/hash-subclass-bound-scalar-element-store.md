# An element store into a `:=`-bound Hash subclass keeps the instance

`my $t := MyH.new; $t<a> = 1` (with `class MyH is Hash {}`) replaced `$t` with
a fresh plain `Hash`: the slot of a bound local holds the instance inside a
container cell, so the store's `is Hash` delegation (ASSIGN-KEY/BIND-KEY on
the backing storage) did not recognize it and the generic hash store
autovivified a new Hash. The delegation now looks through the cell, so the
instance keeps its class and identity, another `:=` alias sees the element,
and a bound `Stash.new` stays a `Stash` (#21626).
