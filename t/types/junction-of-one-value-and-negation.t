use Test;

# A junction reduction of one value is a junction (#23535), and prefix `-` and
# `+^` thread over the values of a junction (#23522).

plan 19;

is ([|] 1, 2).raku, 'any(1, 2)', '[|] of two values';
is ([|] 5).raku, 'any(5)', '[|] of one value';
is ([&] 3).raku, 'all(3)', '[&] of one value';
is ([^] -1).raku, 'one(-1)', '[^] of one value';
is ([&]()).raku, 'all()', '[&] of none';
is ([|] (1, 2),).raku, ([|] 1, 2).raku, 'the one list is the list of values';
is ([\|] 1, 2).map(*.raku).join(' '), 'any(1) any(1, 2)', 'the scan starts with a junction';
is ([\&] 3).map(*.raku).join(' '), 'all(3)', 'the scan of one value';

{
    my class A { }
    my multi infix:<|>(A $a, A $b) { 7 }
    is ([|] A.new, A.new), 7, 'a candidate of the program still answers';
}

is (-any(4)).raku, 'any(-4)', '- of an any junction';
is (-(1 | 2)).raku, 'any(-1, -2)', '- of two values';
is (-(1 | (2 & 3))).raku, 'any(-1, all(-2, -3))', '- of a nested junction';
is (-any('3', 1.5)).raku, 'any(-3, -1.5)', '- of a string and a Rat';
{
    my $j = all(1, 2);
    is (-$j).raku, 'all(-1, -2)', '- of a variable that holds a junction';
}
ok -any(4) == -4, '... which compares';
nok -any(4) == 0, '... and is not 0';
is (+^any(1, 2)).raku, 'any(-2, -3)', '+^ threads as well';
is -4, 0 - 4, '- of a plain value';
is -'4', 0 - 4, '- of a string';
