use v6;
use Test;

# `|` in front of a pair names an argument by the key's string only in an
# argument list. Anywhere else the pair is an item with its own key (#23588).

plan 30;

my $p = (42 => 1);
sub key-of($pair) { $pair.key.^name }

is key-of([|(42 => 1)][0]), 'Int', 'the only item of an array composer';
is-deeply [|$p, 2], [42 => 1, 2], 'an item of an array composer';
is-deeply [1, |$p, 2], [1, 42 => 1, 2], 'an item in the middle';
is-deeply (|$p, 1), (42 => 1, 1), 'an item of a list';
is-deeply (|$p,), (42 => 1,), 'the only item of a list';
is key-of((|$p)[0]), 'Int', 'a slip in parentheses';

{
    my @a = |$p;
    is-deeply @a, [42 => 1], 'the only value assigned to an array';
    @a = 1, |$p;
    is-deeply @a, [1, 42 => 1], 'one of the values assigned';
    @a[0, 1] = |$p, 7;
    is-deeply @a, [42 => 1, 7], 'a slice assignment';
    @a.splice(0, 1, (|$p, 9));
    is-deeply @a, [42 => 1, 9, 7], 'a list given to .splice';
}
{
    my %h{Any} = |$p, 5 => 2;
    is-deeply %h.keys.map(*.^name).unique.List, ('Int',), 'the keys of an object hash';
    is-deeply [|%h].map(*.key).sort.List, (5, 42), 'an object hash slips its own keys';
    my @a = |%h, 1;
    is @a.elems, 3, 'a slipped object hash in an assignment';
    is-deeply @a.grep(Pair).map(*.key.^name).unique.List, ('Int',), '... keeps its keys';
}
{
    my @keys;
    @keys.push(key-of($_)) for |$p;
    for |$p, (3 => 4) { @keys.push(key-of($_)) }
    is-deeply @keys, ['Int', 'Int', 'Int'], 'the source of a for loop';
}
is-deeply (1, 2).map({ |$p }).List, (42 => 1, 42 => 1), 'the value of a block';
is-deeply (|$p xx 2).List, (42 => 1, 42 => 1), 'an operand of xx';
is-deeply [(1 ?? |$p !! 2), 3], [42 => 1, 3], 'an arm of a conditional';
is-deeply [do { |$p }, 3], [42 => 1, 3], 'the value of a do block';
sub tail { |$p }
is-deeply [tail()], [42 => 1], 'the value of a routine';
sub seven { 7 }
is-deeply [1, |$p, seven()], [1, 42 => 1, 7], 'a call after the slip';
is-deeply (1, |$p, seven()), (1, 42 => 1, 7), 'a call after the slip in a list';

# An argument list still names an argument.
sub args(*@a, *%h) { (@a.List, %h.List) }
class C { method args(*@a, *%h) { (@a.List, %h.List) } }
my $named = ((), ('42' => 1,));
is-deeply args(|$p), $named, 'an argument of a routine';
is-deeply args(|$p, seven()), ((7,), ('42' => 1,)), 'followed by a call';
is-deeply C.args(|$p), $named, 'an argument of a method';
is-deeply &args.(|$p), $named, 'an argument of a code object';
is-deeply args((|$p,)), ((42 => 1,), ()), 'a list argument holds the pair';
is-deeply args([|$p]), ((42 => 1,), ()), 'an array argument holds the pair';
is-deeply \(|$p).hash.List, ('42' => 1,), 'a capture';
is-deeply args(|tail()), ((42 => 1,), ()), 'a slip of a slip passes the pair as it is';
