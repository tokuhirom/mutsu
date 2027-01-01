use v6;
use Test;

# The atomic operations write the container `$_` or a sigilless variable is
# bound to (#25917).

plan 19;

{ my @a = 3, 4; for @a { cas($_, 3, 10) }; is-deeply @a, [10, 4], 'cas in a for' }
{ my @a = 3, 4; cas($_, 3, 10) for @a; is-deeply @a, [10, 4], 'cas with a for modifier' }
{ my @a = 3, 4; for @a[0, 1] { cas($_, 3, 10) }; is-deeply @a, [10, 4], 'over a slice' }
{ my @a = 3, 4; for @a { cas(($_), 3, 10) }; is-deeply @a, [10, 4], 'in parentheses' }
{ my @a = 3, 4; @a.map({ cas($_, 3, 10) }).eager; is-deeply @a, [10, 4], 'cas in a map' }
{ my @a = 3, 4; for @a { atomic-assign($_, 9) }; is-deeply @a, [9, 9], 'atomic-assign' }
{ my @a = 3, 4; for @a { $_ ⚛= 5 }; is-deeply @a, [5, 5], '⚛=' }
{ my $x = 3; given $x { cas($_, 3, 10) }; is $x, 10, 'cas in a given' }
{ my $x = 3; given $x { is cas($_, 4, 10), 3, 'cas answers the value it saw' }; is $x, 3, 'and stores nothing' }
{ my $x = 3; given $x { is ⚛$_, 3, '⚛$_ reads it' } }
{ my atomicint $n = 3; given $n { $_⚛++; $_ ⚛+= 4 }; is $n, 8, 'integer operations on the topic' }
{ $_ = 3; cas($_, 3, 10); is $_, 10, 'the $_ of the file' }
{ sub f { $_ = 3; if 1 { cas($_, 3, 10) }; $_ }; is f(), 10, 'the $_ of a routine' }
{ my \t = my $x = 3; cas(t, 3, 10); is $x, 10, 'a sigilless variable' }
{ my \t = my $x = 3; cas(t, * + 1); is $x, 4, 'with a code argument' }
{ my \t = my $x = 3; t ⚛= 4; is $x, 4, '⚛= on one' }
{ sub f(\t) { cas(t, 3, 10) }; my $x = 3; f($x); is $x, 10, 'a sigilless parameter' }
{ my $x = 3; cas(($x), 3, 10); is $x, 10, 'a variable in parentheses' }
