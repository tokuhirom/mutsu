# `my $*x = ...` in a routine has a short store

Declaring a dynamic variable in a routine ran the whole scalar store and the
by-name environment writer, though all it has to leave behind is one named
container that callees find. An untyped `my $*x = <value>` now builds that
container directly.
