use Test;

# An IterationBuffer's `.clone` is another IterationBuffer, a copy of its
# elements, so a `multi` with an `IterationBuffer:D` candidate keeps choosing
# it for the copy (#20115; Array::Sorted::Util's `t/05-iterationbuffer`).
# Every expected value was checked against rakudo.

plan 8;

my $buf := IterationBuffer.new;
$buf.push($_) for 1..3;
my $copy := $buf.clone;

is $copy.^name, 'IterationBuffer', 'the clone is an IterationBuffer';
is $copy.elems, 3, 'it holds the elements';
is-deeply $copy.List, (1, 2, 3), 'in order';
nok $copy ~~ Positional, 'it is no more Positional than the original';

$copy.push(4);
is $buf.elems, 3, 'pushing to the clone leaves the original alone';
is $copy.elems, 4, 'and grows the clone';

my multi sub which(@a) { 'array' }
my multi sub which(IterationBuffer:D $b) { 'buffer' }
is which($buf), 'buffer', 'the original takes the IterationBuffer candidate';
is which($copy), 'buffer', 'so does the clone';
