# `.reduce`/`.produce` run a plain block as a light call: what a step can see
# and do stays the same.
use Test;

plan 31;

my @a = 3, 1, 4, 1, 5;

# Several rounds, so that the block settles.
for ^3 {
    is @a.reduce({ $^x + $^y }), 14, 'placeholders';
    is reduce({ $^x ~ $^y }, @a), '31415', 'as a sub';
}
is @a.reduce(* + *), 14, 'whatever code';
is @a.reduce(-> $x, $y { $x max $y }), 5, 'pointy block';
is @a.reduce(-> Int $x, Int $y { $x * $y }), 60, 'typed parameters';
is-deeply @a.produce({ $^x + $^y }).List, (3, 4, 8, 9, 14), 'produce';
is-deeply produce({ $^x ~ $^y }, <a b c>).List, ('a', 'ab', 'abc'), 'produce as a sub';

# Three at a time.
is (1..5).reduce(-> $x, $y, $z { "($x $y $z)" }), '((1 2 3) 4 5)', 'three parameters';

# Loop control.
is (1..10).reduce({ last if $^y > 4; $^x + $^y }), 10, 'last keeps the accumulator';

# What it captures.
my $count = 0;
is @a.reduce({ $count++; $^x + $^y }), 14, 'a block with a side effect';
is $count, 4, 'one call per step';
my $k = 10;
is @a.reduce({ $^x + $^y * $k }), 113, 'captured variable';

# The result is a value.
my $held = 0;
my $r = @a.reduce({ $held = $^x + $^y; $held });
$held = 99;
is $r, 14, 'an assigned result is a copy';
my $b := @a.reduce({ $held = $^x + $^y; $held });
$held = 99;
is $b, 99, 'a bound result is the variable the block ended in';

# Elements that something else holds the containers of.
my $kept = @a.sort;
is @a.reduce({ $^x ~ $^y }), '31415', 'after a kept sort';
is @a.reduce(* + *), 14, 'whatever code after a kept sort';
is-deeply @a.produce({ $^x + $^y }).List, (3, 4, 8, 9, 14), 'produce after a kept sort';
is $kept.join, '11345', 'the kept sort';

# Pairs, lists and hashes are elements.
is (a => 1, b => 2).reduce({ $^x.key ~ $^y.key }), 'ab', 'pairs are positional';
is-deeply ((1, 2), (3, 4)).reduce({ (|$^x, |$^y) }), (1, 2, 3, 4), 'lists';
is ({ a => 1 }, { b => 2 }).reduce({ %(|$^x, |$^y) }).keys.sort.join, 'ab', 'hashes';

# return, die, wrong type.
sub f(@l) { @l.reduce({ return 'out' if $^y == 4; $^x + $^y }); 'end' }
is f(@a), 'out', 'return leaves the routine';
throws-like { @a.reduce({ die 'boom' if $^y == 4; $^x + $^y }) }, Exception, message => 'boom', 'die';
dies-ok { (1, 'x').reduce(-> Int $x, Int $y { $x + $y }) }, 'type check';

# Subs and nested calls.
sub add($x, $y) { $x + $y }
is @a.reduce(&add), 14, 'a sub';
is ((1, 2), (3, 4)).reduce({ $^x.reduce({ $^a + $^b }) + $^y.reduce({ $^c * $^d }) }), 15, 'nested';
{
    my $*D = 5;
    is @a.reduce({ $^x + $^y + $*D }), 34, 'dynamic variable';
}
