# A wrap of one clone of a nested sub leaves the other clones alone

Each call of `sub mk($n) { sub g { "g$n" }; &g }` makes a new clone of `g`.
After `my $a = mk(1); my $b = mk(2); $a.wrap(...)`, calling `$b` ran the
wrapper too: the two clones shared one record of their wraps until the
first wrap, which came too late to tell them apart. Once a `&g` value of a
nested routine is handed out, the next entry of its scope now makes the
clone with a record of its own, as rakudo does (#20889).
