use Test;

# `:nth(*)` selects the last match, a single Match like `:nth(*-1)` and an
# integer `:nth`, not a one-element List (#21238).

plan 7;

my $m = "a1b2c3".match(/\d/, :nth(*));
isa-ok $m, Match, '.match(:nth(*)) is a Match';
is ~$m, '3', 'it is the last match';
is $m.from, 5, 'with the last match\'s position';
isa-ok "a1b2c3".match(/\d/, :nth(*-1)), Match, ':nth(*-1) is still a Match';
is-deeply "abc".match(/\d/, :nth(*)), Nil, 'no match at all is Nil';
is "a1b2c3".match(/\d/, :nth(1, 3)).elems, 2, 'a list of indices is still a List';

"a1b2c3" ~~ m:nth(*)/\d/;
isa-ok $/, Match, 'm:nth(*) sets $/ to a Match';
