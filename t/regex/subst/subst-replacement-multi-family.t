use Test;

# A `proto`/`multi` family passed to `.subst` as `&name` is called with the
# Match and dispatches to the candidate that accepts it (Num::HexFloat's
# `$src.subst($RE_HEXFLOAT, &from-hexfloat, :g)`).

plan 3;

proto g($x) {*}
multi g(Match:D $m) { "[" ~ $m ~ "]" }
multi g(Str:D $s) { "S" }
is "a1b2".subst(/\d/, &g, :g), 'a[1]b[2]', 'a proto family receives the Match';

multi h(Match:D $m) { "M" }
multi h(Str $s) { "S" }
is "a1b".subst(/\d/, &h), 'aMb', 'a multi family without an explicit proto';

sub f(Match:D $m) { "<" ~ $m ~ ">" }
is "a1b2".subst(/\d/, &f, :g), 'a<1>b<2>', 'a plain sub still receives the Match';
