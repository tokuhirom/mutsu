use v6;
use Test;

# `IterationBuffer.Slip` is a Slip over the buffer itself, as rakudo's is
# (its `$!reified` is the buffer), so an element pushed later shows through
# (#17658, ADR-17658).

plan 14;

my $ib := IterationBuffer.new;
$ib.push($_) for 1..3;
my $s = $ib.Slip;
$ib.push('z');

is $s.elems, 4, 'a later push shows through the Slip';
is-deeply (0, $ib.Slip, 9), (0, 1, 2, 3, 'z', 9), 'the Slip flattens into a list';
is (0, |$ib.Slip, 9).elems, 6, 'and under a prefix |';
my @a = 7, $ib.Slip;
is-deeply @a, [7, 1, 2, 3, 'z'], 'and into an Array assignment';
is $s.raku, '$(slip(1, 2, 3, "z"))', 'a $-held Slip renders itemized';
isa-ok $ib.Slip, Slip, 'it is a Slip';
ok $s ~~ Slip, 'it smartmatches Slip';
is $ib.Slip.map(* x 2).join(','), '11,22,33,zz', 'it maps';
is (1, IterationBuffer.new.Slip, 2).elems, 2, 'an empty buffer slips in nothing';

my $taken = $ib.Slip;
my @copy = 0, $taken;
$ib.push('w');
is-deeply @copy, [0, 1, 2, 3, 'z'], 'flattening reads the elements at that moment';

# Each `.Slip` is its own object, as in rakudo.
{
    my $b := IterationBuffer.new;
    $b.push(1);
    my $x = $b.Slip;
    my $y = $b.Slip;
    nok $x === $y, 'two Slips of one buffer are distinct objects';
    isnt $x.WHICH, $y.WHICH, 'with distinct .WHICH';
    ok $x === $x, 'a Slip is itself';
    nok IterationBuffer.new.Slip === Empty, 'an empty buffer\'s Slip is not Empty';
}
