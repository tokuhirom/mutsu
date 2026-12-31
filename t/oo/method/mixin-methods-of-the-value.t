use Test;

# What the methods of a value read when a role or a string is mixed into it
# (#25784). Every expectation is what Rakudo answers.

plan 36;

role Q { }
role R { method Str { 'rr' } }

# `++`, `--` and the ranges
{
    my $x = 2.5 but Q;
    $x++;
    is $x, 3.5, '++ on a Rat with a role';
    does-ok $x, Q, '... keeps the role';
    $x--;
    does-ok $x, Q, '-- keeps it, too';
}
{
    my $x = 'az' but Q;
    $x++;
    is $x, 'ba', '++ on a string with a role';
    does-ok $x, Q, '... keeps the role';
}
{
    my $x = 5 but Q;
    $x++;
    is $x.^name, 'Int', '++ on an Int gives a plain one';
}
{
    my $x = <2.5>;
    $x++;
    is $x.^name, 'Rat', '++ on an allomorph gives a plain number';
}
is (('a' but Q) .. 'd').elems, 4, 'a string with a role begins a Range';
is (('a' but Q) .. 'd').join, 'abcd', '... of the strings up to its end';
is (('a' but Q) ... 'd').join, 'abcd', 'a string with a role begins a sequence';
is (('aa' but Q) ... 'ad').join(' '), 'aa ab ac ad', '... of longer strings';
is (('aa' but Q) ... *).head(3).join(' '), 'aa ab ac', '... without an end';
is (('d' but Q) ... 'a').join, 'dcba', '... downwards';

# `.fmt` formats what a collection holds
is ([1, 2] but 'l i').fmt('%s'), '1 2', '.fmt of a list with a string';
is ([1, 2] but 'l i').fmt('%d', ','), '1,2', '... with a separator';
is ([1, 2] but R).fmt('%s'), '1 2', '... with a role that has a Str';
is ((1 .. 3) but 'l i').fmt('%d'), '1 2 3', '.fmt of a Range';
is ({ a => 1 } but 'al').fmt('%s-%s'), 'a-1', '.fmt of a hash';
is ((a => 1) but 'al').fmt('%s=%s'), 'a=1', '.fmt of a Pair';
is (bag(<a a>) but 'al').fmt('%s=%s'), 'a=2', '.fmt of a Bag';
is (set('a') but 'al').fmt('%s'), 'a', '.fmt of a Set';

# A string's own characters
ok ('ab' but 'c d') ~~ /^ab$/, 'a regex searches the string itself';
ok ('ab' but R) ~~ /^ab$/, '... also with a role that has a Str';
ok (5 but 'al') ~~ /^al$/, 'a number is read through the string';
ok (5 but R) ~~ /^rr$/, '... or through the Str of the role';
{
    my $x = 'ab' but 'c d';
    $x ~~ tr/a/x/;
    is $x, 'xb', 'tr/// works on the string itself';
}
{
    my $x = 'ab' but 'c d';
    $x ~~ s/a/x/;
    is $x.substr(0), 'ab', 's/// reads the string mixed in';
}
is ('ab' but 'c d').indent(2), '  c d', '.indent adds to the string mixed in';
is ('ab' but R).indent(2), '  rr', '... and to the Str of a role';
is ('ab' but 'c d').indent(0), 'ab', '... but adding nothing gives the string itself';

# An allomorph
is (<3> but 'al').gist, '3', '.gist of an allomorph is the text it was written with';
is (<3.5> but 'al').gist, '3.5', '... of a RatStr';
is (<3> but 'al').Str, 'al', '... but .Str is the string mixed in';
like (<3> but 'al').raku, /'"al"'/, '.raku writes the string mixed in';

# A type object
throws-like { (Int but 'in').substr(1) }, X::Multi::NoMatch, 'a type object with a string has no text';
throws-like { (Int but 'in').contains('n') }, X::Multi::NoMatch, '... to search in';
