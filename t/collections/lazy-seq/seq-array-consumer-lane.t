use Test;

# `<seq>.Array` with no arguments takes the short path of `.join` and `.flat`
# (#23292). The answers are those of the full path.

plan 14;

is-deeply ((1, 2) Z <a b>).Array, [(1, 'a'), (2, 'b')], 'a zip';
is-deeply (1, 2, 3).map(* * 2).Array, [2, 4, 6], 'a deferred .map';
is-deeply "a b".words.Array, ['a', 'b'], 'an iterator-backed Seq';
is-deeply (gather { take 1; take 2 }).Array, [1, 2], 'a gather';
is (1, 2).Seq.Array.WHAT.raku, 'Array', 'the result is an Array';
is (1, Nil, 3).map({ $_ }).Array.raku, '[1, Any, 3]', 'Nil becomes the default element';
ok (1..*).map(* + 1).Array.is-lazy, 'an endless source stays lazy';

{
    my $s = (1, 2, 3).map(* * 2);
    $s.Array;
    throws-like { $s.Array }, X::Seq::Consumed, 'the Seq is consumed';
}
{
    my $c = (1, 2).map(* + 1).cache;
    is-deeply $c.Array, [2, 3], 'a cached Seq';
    is-deeply $c.Array, [2, 3], 'a cached Seq, again';
}
{
    my @a = 1, 2;
    my @b := (@a Z @a).flat.Array;
    @b[0] = 9;
    is-deeply @a, [1, 2], 'the elements are containers of their own';
    @b.push(5);
    is @b.elems, 5, 'the result grows';
}
{
    my class S is Seq { method Array { 'mine' } }
    is S.new((1, 2).iterator).Array, 'mine', 'a subclass answers with its own method';
}
throws-like { (1, 2).map({ die 'boom' }).Array }, X::AdHoc, message => 'boom', 'an exception in the source comes out';
