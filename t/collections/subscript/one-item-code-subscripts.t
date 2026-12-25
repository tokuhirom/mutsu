use v6;
use Test;

# A `[...]` whose index needs the element count, on a value that does not do
# Positional: the code gets the value's own `.elems`, and the value is then
# read as a list of one item, itself.

plan 24;

{
    my %h = a => 1;
    is-deeply %h[*-1], {a => 1}, 'the last item of a one-key hash is the hash';
    is-deeply %h[*-1, *-1], ({a => 1}, {a => 1}), 'in a slice too';
    is-deeply %h[0 .. *-1], ({a => 1},), 'and in a range';
    is-deeply %h[1 .. *-1], (), 'an empty range reads nothing';
    is-deeply %h[* / 2], {a => 1}, 'a fractional position is truncated';
    is-deeply %h[{ 0 }], {a => 1}, 'a block as the index';
    my $f = %h[*-2];
    isa-ok $f, Failure, 'before the first item';
    is $f.exception.message,
        'Effective index out of range. Is: -1, should be in 0..0', 'its message';
    $f.so;
}
{
    my %h = a => 1, b => 2;
    is-deeply %h[*-2], {a => 1, b => 2}, 'the count is the number of keys';
    my $f = %h[*-1];
    isa-ok $f, Failure, 'so *-1 of two keys is past the only item';
    $f.so;
}
{
    my %h;
    is-deeply %h{*-1}, Any, 'code between braces is a key';
}
{
    is-deeply set(<a>)[*-1], set(<a>), 'a Set';
    is-deeply bag(<a>)[*-1], bag(<a>), 'a Bag';
    is-deeply mix(<a>)[*-1], mix(<a>), 'a Mix';
}
{
    class Plain { has $.a = 4 }
    my $x = Plain.new;
    ok $x[*-1] === $x, 'an object';
    ok $x[*][0] === $x, 'the whole of an object is a list of it';
    is $x[*].elems, 1, 'of one item';
    is $x[*-1, 0].elems, 2, 'a slice of an object';
    my $f = $x[*-2];
    isa-ok $f, Failure, 'before the only item of an object';
    $f.so;
}
{
    class Counted { method elems { 3 } }
    my $x = Counted.new;
    ok $x[*-3] === $x, 'the elems of the class is what the code gets';
    class Indexed { method elems { 3 }; method AT-POS($i) { "p$i" } }
    is Indexed.new[*-1], 'p2', 'an AT-POS of the class answers';
}
is Buf.new(1, 2, 3)[*-1], 3, 'a Buf still counts its elements';
{
    'abc' ~~ /(.)(.)/;
    is $/[*-1], 'b', 'a Match still counts its captures';
}
{
    try die 'x';
    isa-ok $!.backtrace[*-1], Backtrace::Frame, 'a Backtrace still counts its frames';
}
