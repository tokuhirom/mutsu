use v6;
use Test;

# `temp` and `let` save the container that their operand answers, also when the
# operand is no variable: an entry of a pseudo-package, a symbolic name, a call
# of an `is rw` routine or a conditional.

plan 27;

my $y = 5;
{ temp OUTER::<$y> = 6; is $y, 6, 'temp OUTER::<$y> = v assigns' }
is $y, 5, '... and is restored';
{ temp OUTER::<$y>; $y = 9; is $y, 9, 'a bare temp OUTER::<$y>' }
is $y, 5, '... is restored';
{ temp $OUTER::y = 6; is $y, 6, 'temp $OUTER::y = v assigns' }
is $y, 5, '... and is restored';
{ temp OUTER::<$y> += 6; is $y, 11, 'temp OUTER::<$y> += v' }
is $y, 5, '... and is restored';
{ let OUTER::<$y> = 6; Nil }
is $y, 5, 'let OUTER::<$y> is restored by a block that fails';
{ let OUTER::<$y> = 6; 1 }
is $y, 6, '... and kept by one that succeeds';
$y = 5;
{ is (temp OUTER::<$y>) + 1, 6, 'temp OUTER::<$y> as an operand' }
{ my $x = temp OUTER::<$y> = 6; is $x, 6, '... and as an initializer' }
is $y, 5, '... and is restored';

my @a = 5;
{ temp OUTER::<@a> = 6, 7; is-deeply @a, [6, 7], 'temp OUTER::<@a> takes a list' }
is-deeply @a, [5], '... and is restored';

sub caller-temp { temp CALLER::<$zz> = 7; CALLER::<$zz> }
{
    my $zz is dynamic = 42;
    is caller-temp(), 7, 'temp CALLER::<$zz>';
    is $zz, 42, '... and is restored';
}

{ temp $::('y') = 6; is $y, 6, 'temp $::($name)' }
is $y, 5, '... and is restored';

sub place is rw { $y }
{ temp place() = 7; is $y, 7, 'temp f() of an is rw routine' }
is $y, 5, '... and is restored';
{ temp (1 ?? $y !! @a[0]) = 7; is $y, 7, 'temp over a conditional' }
is $y, 5, '... and is restored';

sub by-rw($c is rw) { temp $c = 5.5; $c }
by-rw($y);
is $y, 5, 'temp of an is rw parameter restores the caller\'s variable';
sub by-array(@c) { temp @c = 3; }
by-array(@a);
is-deeply @a, [5], 'temp of an @ parameter restores the caller\'s array';

sub value { 5 }
throws-like { temp value() = 6 }, X::Localizer::NoContainer, 'temp over a call that answers a value';
throws-like { my $c := 5; temp $c = 6 }, X::Localizer::NoContainer, 'temp over a variable bound to a value';
