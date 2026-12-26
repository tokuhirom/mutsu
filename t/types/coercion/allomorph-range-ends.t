use Test;

# A range keeps the allomorphs it was written with as its ends, and counts with
# their numbers (#23962).

plan 40;

is (<1> .. <10>).raku, 'IntStr.new(1, "1")..IntStr.new(10, "10")', '.raku of two allomorph ends';
is (<1> .. 3).raku, 'IntStr.new(1, "1")..3', 'the left end only';
is (1 .. <3>).raku, '1..IntStr.new(3, "3")', 'the right end only';
is (<1> ^..^ <3>).raku, 'IntStr.new(1, "1")^..^IntStr.new(3, "3")', 'excluded ends';
is (0 ..^ <3>).raku, '^3', 'from 0 up to an excluded end';
is (<1> .. "3").raku, 'IntStr.new(1, "1")..3', 'a string end becomes a number';
is ("1" .. <3>).raku, '"1"..IntStr.new(3, "3")', 'a string start stays one';
is (<1> .. *).raku, 'IntStr.new(1, "1")..Inf', 'an open end';
is (<1.5> .. <3>).raku, 'RatStr.new(1.5, "1.5")..IntStr.new(3, "3")', 'a RatStr';
is (<1> .. <10>).gist, (<1> .. <10>).raku, '.gist is .raku';
is (^<3>).raku, '^3', 'the prefix';
isa-ok (^<3>).max, IntStr, '.max of the prefix';
isa-ok (^<3.5>).max, Rat, 'which makes another allomorph a number';
is-deeply (^<3>).list, (0, 1, 2), 'its elements';
{
    my $n = <3>;
    my @seen;
    @seen.push($_) for ^$n;
    is-deeply @seen, [0, 1, 2], 'a loop over it';
}
isa-ok (<1> .. <10>).min, IntStr, '.min';
isa-ok (<1> .. <10>).max, IntStr, '.max';
isa-ok (<1> .. <10>).bounds[1], IntStr, '.bounds';
nok (<1> .. <10>) eqv (1 .. 10), 'not eqv to the plain range';
ok (<1> .. <10>) eqv (<1> .. <10>), 'eqv to the same range';

is-deeply (<1> .. <3>).list, (1, 2, 3), 'the elements are plain integers';
is-deeply (<1.5> .. <3>).list, (<1.5>, 2.5), 'a fractional start is handed out as written';
is-deeply [<1> .. <3>], [1, 2, 3], 'in an array';
is (<1> .. <10>).elems, 10, '.elems';
is (<1> .. <10>).sum, 55, '.sum';
is-deeply (<1> .. <10>).int-bounds, (1, 10), '.int-bounds';
ok (<1> .. <10>).is-int, '.is-int';
is-deeply (<1> .. <3>).reverse.List, (3, 2, 1), '.reverse';
is-deeply (<1> .. <3>) + 1, 2 .. 4, 'moved by a number';
ok 5 ~~ <1> .. <10>, 'a smartmatch';
is-deeply (<1> .. *).head(3).List, (1, 2, 3), 'an open range';
is 'abcde'.substr(<1> .. <2>), 'bc', 'substr';
{
    my @a = 1..5;
    is-deeply @a[<1> .. <2>], (2, 3), 'an array slice';
    my @seen;
    @seen.push($_) for <1> .. <3>;
    is-deeply @seen, [1, 2, 3], 'a for loop';
    @seen = ();
    @seen.push($_) for ^<3>;
    is-deeply @seen, [0, 1, 2], '... up to an excluded end';
    @seen = ();
    for 1 ^..^ <4> -> $i { @seen.push($i) }
    is-deeply @seen, [2, 3], '... between excluded ends';
    @seen = ();
    for <1> ^.. <4> -> $i, $j { @seen.push($i, $j) if $j; last }
    is-deeply @seen, [2, 3], '... two at a time';
    is-deeply (do for ^<2> { $_ }), (0, 1), '... whose values are collected';
}
is-deeply Range.new(<1>, <3>).list, (1, 2, 3), 'Range.new counts too';
is Range.new(<1>, <3>, :excludes-max).raku, 'IntStr.new(1, "1")..^IntStr.new(3, "3")', 'and keeps the ends';
