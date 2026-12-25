use Test;

# A typed loop parameter over an integer range is checked as over a list.

plan 14;

sub outcome(&code) { my $r = try { code(); 'ok' }; $r // $!.^name }
constant BIND = 'X::TypeCheck::Binding::Parameter';

is outcome({ for 1..3 -> Str $i { } }), BIND, '1..3 -> Str';
is outcome({ for 1..3 -> Num $i { } }), BIND, '1..3 -> Num';
is outcome({ for ^3 -> Str $i { } }), BIND, '^3 -> Str';
is outcome({ for ^3 -> Str:D $i { } }), BIND, '^3 -> Str:D';
is outcome({ my $n = 3; for 1..$n -> Str $i is copy { } }), BIND, 'is copy';
is outcome({ for 1..Inf -> Str $i { last } }), BIND, 'an endless range';
is outcome({ for ^0 -> Str $i { } }), 'ok', 'an empty range checks nothing';

subset Big of Int where * > 1;
my @seen;
is outcome({ for 2..3 -> Big $i { @seen.push: $i } }), 'ok', 'a subset that takes each item';
is-deeply @seen, [2, 3], '... which are bound';
is outcome({ for 1..3 -> Big $i { } }), BIND, 'a subset that refuses one';

my @s;
for 1..2 -> Str() $s { @s.push: $s }
is-deeply @s, ['1', '2'], 'a coercion type coerces';

my $sum = 0;
for 1..1000 -> Int $i { $sum += $i }
is $sum, 500500, 'Int';
$sum = 0;
for 1..1000 -> UInt $i { $sum += $i }
is $sum, 500500, 'UInt';

$_ = 'outer';
try { for 1..3 -> Str $i { } }
is $_, 'outer', 'the topic is restored after the refusal';
