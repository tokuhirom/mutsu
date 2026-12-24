use Test;

# `Str.index` / `Str.rindex` bind like rakudo's multis: `@needles` candidates
# for a Str with an Int position (or none), the Cool ones for the rest.
# Measured against rakudo 2026.12.

plan 39;

sub fails-oor(&code, $method, $got, $range, $desc) {
    my $f = code();
    my $e = $f ~~ Failure ?? $f.exception !! Nil;
    $f.so;
    subtest $desc, {
        plan 4;
        isa-ok $e, X::OutOfRange, 'fails with X::OutOfRange';
        is $e.what, "Position in calling '$method'", 'what';
        is $e.got, $got, 'got';
        is $e.range, $range, 'range';
    }
}

# An out-of-range position
fails-oor { "abc".index("a", -1) },         'index',  -1,     '0..3', 'index, negative';
fails-oor { "abc".rindex("a", -1) },        'rindex', -1,     '0..3', 'rindex, negative';
fails-oor { "abc".index(<a b>, -1) },       'index',  -1,     '0..3', 'index, list, negative';
fails-oor { "abc".rindex(<a b>, -1) },      'rindex', -1,     '0..3', 'rindex, list, negative';
fails-oor { "abc".index("a", 2**70) },      'index',  2**70,  '0..3', 'index, big';
fails-oor { "abc".rindex(<a b>, 2**70) },   'rindex', 2**70,  '0..3', 'rindex, list, big';
fails-oor { 12321.index(2, "-1") },         'index',  -1,     '0..5', 'index on an Int, a Str position';

# A position past the end
is-deeply "abc".index("a", 10), Nil, 'index past the end finds nothing';
is-deeply "abc".rindex("", 10), Nil, 'rindex of the empty string past the end';
is-deeply "abc".rindex("abcdef", 10), Nil, 'rindex of a needle longer than the string';
throws-like { "abc".rindex("c", 10) }, Exception,
    message => 'index start offset (10) out of range (0..3)', 'rindex past the end dies';
throws-like { "abc".rindex(<a b>, 3) }, Exception,
    message => 'index start offset (3) out of range (0..3)', 'rindex at the end dies';

# What a position may be
is "abcabc".index("a", 2.7), 3, 'a Rat position is truncated';
is "abcabc".index("a", True), 3, 'a Bool position is an Int';
throws-like { "abc".index("a", "xyz") }, X::Str::Numeric, 'a non-numeric position dies';
throws-like { "abc".index("a", Int) }, X::Multi::NoMatch, 'a type object is no position';

# A list of needles is anything Positional
is "abcabc".index(<c b>, 3), 4, 'index, List';
is "abcabc".rindex(["c", "b"], 3), 2, 'rindex, Array';
is "abcabc".index(<c b>.Seq, 3), 4, 'index, Seq';
is "abcabc".rindex(<c b>.Seq), 5, 'rindex, Seq';
is "abc3".index(1..3), 3, 'index, Range';
is "a1b2".rindex(1..2, 3), 3, 'rindex, Range';
is-deeply "abc".index((), 1), Nil, 'no needles find nothing';
is "abcabc".index(("", "b"), 3), 3, 'an empty needle in the list matches at the position';
{
    my class Needle { method Str { "c" } }
    is "abc".index((Needle.new,)), 2, 'an object needle is asked for its Str';
}

# The Cool candidates keep a List, except index with a position
is 12321.index((2, 3)), 1, 'index on an Int keeps the List';
is-deeply 12321.index((2, 3), 2), Nil, 'index on an Int with a position joins it';
is 12321.rindex((2, 3), 2), 2, 'rindex on an Int with a position keeps it';
is-deeply "abc".index(<b c>, "1"), Nil, 'and so does index on a Str with a Str position';
is "ab c".index(<b c>, "1"), 1, 'which searches for the joined string';

# Adverbs
is "aBc".index(<b c>, :i), 1, ':i applies to a list';
is "aBc".index(<b c>, 1, :i), 2, 'but not to a list with a position';
is "aBcab c".index(<b c>, "1", :i), 4, ':i applies to the joined string';
is "abcaBc".index("B", 2, :i), 4, ':i applies to one needle with a position';

# The subs
is index("abcabc", <c b>.Seq), 1, 'sub index, Seq';
is rindex("a1b2", 1..2), 3, 'sub rindex, Range';

{
    my $item = [<c b>];
    is "abcabc".index($item, 3), 4, 'an itemized Array is still a list';
    my $seq := <c b>.Seq;
    "abc".index($seq);
    is-deeply $seq.List, <c b>, 'a Seq of needles stays readable';
    is "abcabc".index("a", <2>), 3, 'an allomorph position';
}
