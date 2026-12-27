# `.values`, `.kv`, `.pairs`, `.antipairs` and `.list` of a Match, called at one
# site again and again: from a regex, from a grammar with an actions object, and
# at a site that sees matches, arrays and hashes in turn.
use Test;

plan 14;

grammar Sum {
    token TOP  { <num> '+' <num> }
    token num  { (\d) (\d)? }
}

class Numbers {
    method num($/) { make $/.list.map(~*).join }
    method TOP($/) { make $/.values.map(*.made).sum }
}

{
    my $total = 0;
    $total += Sum.parse('12+3', actions => Numbers).made for ^50;
    is $total, 750, '.values and .list in an action, many times';
}

{
    my $m = Sum.parse('12+3');
    my (@values, @kv, @pairs, @anti);
    for ^3 {
        @values = $m.values;
        @kv     = $m.kv;
        @pairs  = $m.pairs;
        @anti   = $m.antipairs;
    }
    is @values.elems, 2, 'a rule matched twice is two values';
    is @values.map(~*).join('|'), '12|3', '... in order';
    is @kv[0], 'num', '.kv starts with the name';
    is @pairs[0].key, 'num', '.pairs';
    is @anti[0].value, 'num', '.antipairs';
}

{
    my @seen;
    for <ab cd> -> $s {
        $s ~~ / (.) (.) /;
        @seen.push: $/.values.map(~*).join('-');
        @seen.push: $/.list.map(~*).join('-');
    }
    is @seen.join(' '), 'a-b a-b c-d c-d', 'a plain match';
}

{
    my @got;
    'xy' ~~ / $<l>=(.) (.) /;
    my $match = $/;
    for $match, [1, 2], { k => 7 }, $match, [3] -> $x {
        @got.push: $x.values.map(~*).join(',');
    }
    is @got[1], '1,2', 'an array at the same site';
    is @got[2], '7', 'a hash at the same site';
    is @got[0], @got[3], 'the match answers the same before and after them';
    is @got[4], '3', 'and an array after a match';
}

{
    my @a = 1, 2, 3;
    for ^3 { $_++ for @a.values }
    is @a.join(','), '4,5,6', "an array's .values still hands out its elements";
}

grammar Own {
    token TOP { <w> }
    token w   { \w+ }
    method values { 'mine' }
}

{
    my $answer;
    $answer = Own.parse('abc').values for ^3;
    is $answer, 'mine', "a grammar's own .values is called";
    is Own.parse('abc').pairs.elems, 1, '... and the others are not affected';
}
