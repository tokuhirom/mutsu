# `my $*x = ...` and `my &f = {...}` in a routine have a short store

Declaring a dynamic variable or a code variable in a routine ran the whole
scalar store and the by-name environment writer, though all it has to leave
behind is one named container that callees find. An untyped declaration now
builds that container directly. `$x = <call that returns a container>` reads
the value out and takes the short scalar store as well.
