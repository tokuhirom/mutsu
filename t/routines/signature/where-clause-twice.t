use v6;
use Test;

# A parameter may have more than one `where` clause: a value passes them all.

plan 18;

sub within($x where * > 1 where * < 5) { $x }
is within(3), 3, 'a value both clauses take';
dies-ok { within(7) }, 'the second clause refuses';
dies-ok { within(0) }, 'the first clause refuses';

sub blocks($x where { $x > 1 } where { $_ < 5 }) { $x }
is blocks(3), 3, 'blocks';
dies-ok { blocks(7) }, 'the second block refuses';

sub matched($x where Str where /a/ where /b/) { $x }
is matched('ab'), 'ab', 'a type and two regexes';
dies-ok { matched('a') }, 'the third clause refuses';

my @ran;
sub ordered($x where { @ran.push('first'); $x } where { @ran.push('second'); True }) { }
ordered(1);
is @ran, 'first second', 'the clauses run in the order written';
@ran = ();
try ordered(0);
nok 'second' (elem) @ran, 'a refused value is not handed on';

multi sized(Int $x where * > 1 where * < 5) { 'in' }
multi sized(Int $x) { 'out' }
is (sized(0), sized(3), sized(7)), 'out in out', 'multi candidates';

sub several(@a where .elems > 1 where .elems < 4) { @a.elems }
is several([1, 2]), 2, 'an array parameter';
sub slurpy(*@a where .elems > 1 where .elems < 4) { @a.elems }
is slurpy(1, 2), 2, 'a slurpy parameter';
sub named(:$x where * > 1 where * < 5) { $x }
is named(x => 3), 3, 'a named parameter';
sub defaulted($x where 3 where Int = 3) { $x }
is defaulted(), 3, 'a default behind them';
sub anonymous($ where * > 1 where * < 5) { 'ok' }
is anonymous(3), 'ok', 'a parameter without a name';

my $pointy = -> $x where * > 1 where * < 5 { $x };
is $pointy(3), 3, 'a pointy block';
dies-ok { $pointy(7) }, 'a pointy block refuses';
my ($first where * > 1 where * < 5, $second) = 3, 4;
is ($first, $second), '3 4', 'a declaration list';
