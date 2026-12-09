use Test;

plan 5;

# A `BEGIN` whose body binds a sigilless name itself (a `my \x`, a `\a`
# parameter of a block or of a routine it calls) runs when the parse reaches
# it (ADR-20414): the name is the body's own, not a term of the unit. It sees
# the unit as the parse has made it so far.

my $u = 1;
my ($a, $b, $c, $d);

BEGIN { my \x = $u; $a = x.raku }
is $a, 'Any', 'a my \x of the body; the BEGIN ran at parse time';

BEGIN { my $f = -> \p { p * 2 }; $b = $f(21) }
is $b, 42, 'a sigilless parameter of a pointy block';

BEGIN { for 3 -> \n { $c = n + 1 } }
is $c, 4, 'a sigilless loop parameter';

sub count(Mu \args) { args.elems }
BEGIN { $d = count((1, 2, 3)) ~ ':' ~ $u.raku }
is $d, '3:Any', 'a sigilless parameter of a routine the BEGIN calls';

my \x = 'unit';
is x, 'unit', 'a unit sigilless term of another name is untouched';

# vim: expandtab shiftwidth=4
