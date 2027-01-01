# Naming a `multi` as a value

`my $f = &p` and `@a.map(&p)` with a `multi sub p` no longer gather and rank
the whole family at every read when its candidates use no variable from
outside.
