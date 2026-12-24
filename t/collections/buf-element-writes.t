use Test;

# The list methods of a Buf hand out its elements as containers, so writing to
# what they give writes the Buf (#23277).

plan 54;

sub written(&code) { my $b = buf8.new(1, 2, 3); code($b); $b.list.join(',') }

is written({ $_++ for $^b.list }), '2,3,4', 'for .list';
is written({ $_++ for $^b.values }), '2,3,4', 'for .values';
is written({ $_++ for $^b.reverse }), '1,2,3', '.reverse is another Buf';
is written({ .value++ for $^b.pairs }), '2,3,4', '.value of .pairs';
is written(-> $b { $b.map({ $_++ }).eager }), '2,3,4', '.map with $_++';
is written(-> $b { $b.map({ $_ = 5 }).eager }), '5,5,5', '.map with $_ =';
is written(-> $b { $b.map({ $_ += 2 }).eager }), '3,4,5', '.map with $_ +=';
is written(-> $b { $b.map(*++).eager }), '2,3,4', '.map(*++)';
is written(-> $b { $b.map(-> $x is rw { $x++ }).eager }), '2,3,4', '.map with an is rw parameter';
is written(-> $b { $b.map({ .++ }).eager }), '2,3,4', '.map with .++';
is written(-> $b { $b.map({ $_ = 4 for $_ }).eager }), '4,4,4', '.map with a loop over $_';
is written(-> $b { $b.grep({ $_++ }).eager }), '2,3,4', '.grep';
is written(-> $b { $b.first({ $_++ == 2 }) }), '2,3,3', '.first stops where it matches';
{
    my $b = buf8.new(1, 2, 3);
    is $b.map({ $_ * 2 }).join(','), '2,4,6', 'a callback that only reads';
    is $b.map({ $_ }).join(','), '1,2,3', 'a callback that answers $_';
    is $b.grep(* > 1).join(','), '2,3', '.grep with a WhateverCode';
    is $b.first(* > 1), 2, '.first with a WhateverCode';
    is $b.map(-> $x, $y? { $x }).join(','), '1,3', 'a callback of two parameters';
}
{
    sub nine($x is rw) { $x = 9 }
    is written(-> $b { $b.map(&nine).eager }), '9,9,9', '.map with a sub';
    is written(-> $b { nine($b.list[0]) }), '9,2,3', 'an element of .list as an is rw argument';
}

is written({ $^b>>++ }), '2,3,4', '$b>>++';
is written({ $^b.list>>++ }), '2,3,4', '$b.list>>++';
is written({ $^b.list[0] = 9 }), '9,2,3', 'a store into .list';
is written({ $^b.list[0, 1] = 8, 9 }), '8,9,3', 'a slice store into .list';

# a list kept in a variable reads as its elements
{
    my $b = buf8.new(1, 2, 3);
    my $l = $b.list;
    is $l.sum, 6, '.sum of a stored .list';
    is $l.max, 3, '.max of a stored .list';
    is :256[@$l], 66051, ':256[] of a stored .list';
    is-deeply $l.Bag, (1, 2, 3).Bag, '.Bag of a stored .list';
    is-deeply $l.first(2), 2, '.first of a stored .list';
    my \v = $b.values;
    is v.map({ $_ }).sum, 6, '.sum of a bound .values';
    is-deeply $b.values.rotor(2).map({ :256[@$_] }).List, (258,), 'the lists .rotor cuts';
}
{
    my @sums;
    for buf8.new(1, 2, 3, 4).list.rotor(2) -> $p { @sums.push($p.sum); sink try $p[0]++ }
    is-deeply @sums, [3, 7], 'the lists a loop over .rotor gets';
}
sub sum-of(blob8 $d) { (@$d, 7).flat.rotor(4).map: { :256[@$_] } }
is sum-of(buf8.new(1, 2, 3)).join(','), '16909063', 'a Buf in a list literal, flattened and cut';

# ASSIGN-POS
is written({ $^b.ASSIGN-POS(1, 9) }), '1,9,3', 'ASSIGN-POS';
is written({ $^b.ASSIGN-POS(4, 9) }), '1,2,3,0,9', 'ASSIGN-POS past the end';
throws-like { buf8.new(1).ASSIGN-POS(-1, 9) }, X::OutOfRange, 'ASSIGN-POS of a negative position';

# subscript adverbs
{
    my $b = buf8.new(5, 6, 7);
    is-deeply $b[0, 2]:kv, (0, 5, 2, 7), ':kv of a slice';
    is-deeply $b[0, 2]:k, (0, 2), ':k of a slice';
    is-deeply $b[0, 2]:v, (5, 7), ':v of a slice';
    is-deeply $b[0, 9]:p, (0 => 5,), ':p leaves out a missing element';
    is-deeply $b[1]:kv, (1, 6), ':kv of one element';
}

# refusals
{
    my $b = blob8.new(1, 2, 3);
    my \int = 'Cannot modify an immutable Int (1)';
    throws-like { $b[0] = 1 }, X::Assignment::RO, message => int, 'a store into a Blob';
    throws-like { $b[0] += 1 }, X::Assignment::RO, message => int, 'a compound store into a Blob';
    throws-like { $b.ASSIGN-POS(0, 1) }, X::Assignment::RO, message => int, 'ASSIGN-POS on a Blob';
    throws-like { $b[9] = 1 }, X::OutOfRange, 'a store past the end of a Blob';
    throws-like { $b[0, 1] = 1, 2 }, Exception,
        message => 'Cannot assign to an immutable value', 'a slice store into a Blob';
    throws-like { $b[0]++ }, X::Multi::NoMatch, 'a step on an element of a Blob';
    throws-like { ++$b[0] }, X::Multi::NoMatch, 'a prefix step on an element of a Blob';
    throws-like { $b[0] := 1 }, X::Bind, 'binding an element of a Blob';
    throws-like { $b.map({ $_ = 5 }).eager }, Exception,
        message => 'Cannot assign to an immutable value', '.map that writes on a Blob';
    is $b.list.join(','), '1,2,3', 'the Blob is as it was';
}
throws-like { buf8.new(1)[0] := 1 }, X::Bind, 'binding an element of a Buf';
{
    my %h = a => buf8.new(1);
    throws-like { %h<a>[0] := 1 }, X::Bind, 'binding an element of a Buf in a Hash';
    my $b = buf8.new(1, 2, 3);
    throws-like { $b.list[5] = 1 }, X::Assignment::RO,
        message => 'Cannot modify an immutable List ((1 2 3))', 'a store past the end of .list';
}
