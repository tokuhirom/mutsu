use Test;

# Reads through `[ ; ]` below a pair or a range, the pairs `.antipairs` makes,
# and the argument lists of `so`, `not`, `Nil.ACCEPTS` and `Map.push`.

plan 52;

# A pair in an array is a list of one under a further dimension.
{
    my @a = (a => 1), (b => 2);
    is-deeply @a[0;0], (a => 1), 'index 0 below a pair is the pair';
    is-deeply @a[*;0].List, ((a => 1), (b => 2)), '* over pairs, then index 0';
    is-deeply @a[*;*].List, ((a => 1), (b => 2)), '* over pairs, then *';
    is-deeply ((a => 1), 2)[0,1;0].List, ((a => 1), 2), 'a list of rows with a pair';
    my %h = a => (x => 5);
    is %h{"a";"x"}, 5, 'a pair in a hash is still read by its key';
}

# A range is a list of its elements.
{
    is (1..4)[1;0], 2, 'an index into a range';
    is-deeply (1..4)[*;0].List, (1, 2, 3, 4), '* over a range';
    is-deeply (1..4).item.[*;*].List, (1, 2, 3, 4), '* over an itemized range';
    is-deeply (1..2, 3..4)[*;*].List, (1, 2, 3, 4), 'ranges below a list';
    is (1..2, 3..4)[1;1], 4, 'an element of an inner range';
    is (1..*)[2;0], 3, 'an endless range';
}

# The key of an antipair is a value, not a container.
{
    is %(a => [1, 3]).antipairs.raku, '([1, 3] => "a",).Seq', 'Hash.antipairs of an array';
    is %(a => (1, 2)).antipairs.raku, '((1, 2) => "a",).Seq', 'Hash.antipairs of a list';
    is Map.new((a => $(1, 2))).antipairs.raku, '((1, 2) => "a",).Seq', 'Map.antipairs';
    is (a => $(1, 2)).antipair.raku, '(1, 2) => "a"', 'Pair.antipair';
    my %h = a => [1, 2];
    %h.antipairs[0].key.push(3);
    is-deeply %h<a>, [1, 2, 3], 'the key is the array itself';
}

# `so` and `not` take one argument.
{
    my @two = 1, 2;
    my @none;
    throws-like { so(|@two) }, X::AdHoc, message => /'expected 1 argument but got 2'/, 'so with two';
    throws-like { not(|@two) }, X::AdHoc, message => /'expected 1 argument but got 2'/, 'not with two';
    throws-like { so(|@none) }, X::AdHoc, message => /'expected 1 argument but got 0'/, 'so with none';
    dies-ok { EVAL 'so(1, 2)' }, 'so(1, 2)';
    dies-ok { EVAL 'not(1, 2)' }, 'not(1, 2)';
    is-deeply so((1, 2)), True, 'one list is one argument';
    is-deeply not(()), True, 'one empty list is one argument';
    is-deeply so(|(5,)), True, 'a slip of one';
    is-deeply (so 1, 2), (True, 2), 'the operator form binds tighter than the comma';
}

# `Nil.ACCEPTS`
{
    is-deeply Nil.ACCEPTS(Nil), True, 'Nil accepts Nil';
    is-deeply Nil.ACCEPTS(Failure), True, 'Nil accepts Failure';
    is-deeply Nil.ACCEPTS(3), False, 'Nil accepts no number';
    is-deeply Nil.ACCEPTS(Any), False, 'Nil does not accept Any';
    throws-like { Nil.ACCEPTS(1, 2) }, X::Multi::NoMatch, 'Nil.ACCEPTS with two arguments';
}

# A Map has only the `push` of `Any`, for an undefined invocant.
{
    my $m = Map.new((a => 1));
    throws-like { $m.push((b => 2)) }, X::Multi::NoMatch,
        message => /'push(Map:D: Pair:D)'/, 'Map.push';
    throws-like { $m.append("b", 2) }, X::Multi::NoMatch,
        message => /'append(Map:D: Str:D, Int:D)'/, 'Map.append';
    is-deeply $m, Map.new((a => 1)), 'the Map is unchanged';
}

is-deeply (1, 2, 3).Slip.of, Mu, 'Slip.of';

# A dimension that counts from the end does so at each level, and is a slice.
{
    my @a = [1, 2], [3];
    is-deeply (@a[*;*-1]:k).List, ((0, 1), (1, 0)), ':k of the last of each row';
    is-deeply (@a[*;*-1]:exists).List, (True, True), ':exists of the last of each row';
    is-deeply (@a[*-1;0]:k).List, ((1, 0),), ':k with *-1 is a list';
    is-deeply (@a[0;*-1]:v).List, (2,), ':v with *-1 is a list';
    is-deeply (@a[*;0..*]:kv).List, ((0, 0), 1, (0, 1), 2, (1, 0), 3), ':kv of open ranges';
    is-deeply (@a[0,*-1;0]:p).List, ((0, 0) => 1, (1, 0) => 3), ':p of a list with *-1';
    is-deeply (@a[*;*-1]:delete).List, (2, 3), ':delete of the last of each row';
    is-deeply @a, [[1], []], 'the last of each row is gone';
}
{
    my @a = [1, 2], [3];
    is-deeply (@a[*;0..*]:delete).List, (1, 2, 3), ':delete of open ranges';
    is-deeply @a, [[], []], 'every element is gone';
}

# The adverbs see the elements of a list that is no array.
{
    my $s = ((1, 2), (3, 4)).Seq.cache;
    is-deeply ($s[*;0]:k).List, ((0, 0), (1, 0)), ':k in a Seq';
    is-deeply $s[1;1]:exists, True, ':exists in a Seq';
    is-deeply ((1..3)[*;0]:kv).List, ((0, 0), 1, (1, 0), 2, (2, 0), 3), ':kv in a range';
    my @b = Buf.new(1, 2), Buf.new(3);
    is-deeply @b[0;1], 2, 'an element of a buffer in an array';
    is-deeply @b[*;*].List, (1, 2, 3), 'the elements of buffers in an array';
    is-deeply (@b[*;0]:k).List, ((0, 0), (1, 0)), ':k in buffers';
    is-deeply ([(a => 1), set(1)][0,1;0]:exists).List, (True, True),
        ':exists of a pair and a set';
    is-deeply [Date.new("2024-01-01"),][0;0]:exists, True, ':exists of an object';
}
