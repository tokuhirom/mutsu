use lib $*PROGRAM.parent(2).add("lib");
use Test;
use ImportedMultiLight;

plan 14;

# The winner of an imported `unit module` multi runs through the light
# bind when its body names no routine like the family (#22860); every
# other shape keeps the general call.
my $s = 0e0;
$s += numerical(1 / $_, Num) for 1..50;
ok $s > 4.4 && $s < 4.5, 'imported multi with a nameless Num parameter, in a loop';
isa-ok numerical(1/3, Num), Num, 'the type-only candidate wins';
isa-ok numerical(1/3, Rat), Rat, 'a winner that calls the family by name';
isa-ok numerical(1/3, :working-precision(Rat)), Rat, 'the named candidate';

is kind(5), 'int 5', 'Int candidate';
is kind('a'), 'str a', 'Str candidate';
is kind(500), 'big int 500', 'where-constrained winner defers with callsame';
throws-like { kind(1.5) }, X::Multi::NoMatch, 'no candidate still refuses';

is scaled(3), 30, 'a winner reading a module lexical';
is scaled('ab'), 'abab', 'the sibling candidate';

is again(7), 's:7', 'samewith from the winner re-dispatches the family';
is nexted(4), 'int>num', 'callsame from the winner reaches the next candidate';

my $total = 0;
$total += kind($_).chars for 1..20;
is $total, 111, 'repeated calls keep picking the right candidate';
my @r = (1, 'x', 2).map({ kind($_) });
is-deeply @r, ['int 1', 'str x', 'int 2'], 'alternating argument types';
