use Test;

# What the methods of a value read when a role or a string is mixed into it
# (#25784). Every expectation is what Rakudo answers.

plan 64;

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

# A list, a hash or a Pair is searched by what it holds
ok ((1, 2) but R) ~~ /^\d+$/, 'a regex searches the elements of a list with a role';
nok ((1, 2) but R) ~~ /r/, '... and not the Str of the role';
ok (set(1) but R) ~~ /1/, 'the same for a Set';
ok ((1, 2).Seq but R) ~~ /1/, '... a Seq';
ok ((a => 1) but R) ~~ /a/, '... a Pair';
ok ({ a => 1 } but 'zz') ~~ /a/, '... and a hash with a string';
ok (<3> but 'ab') ~~ /3/, 'an allomorph is searched as it was written';

# `.grep` and `.first` read the string mixed in
is ('abc' but '3', 'x').grep(/a/).elems, 0, '.grep does not search the string itself';
is ('abc' but '3', 'x').grep(/3/).elems, 1, '... but the one mixed in';
ok ('abc' but '3', 'x').first(/3/).defined, 'so does .first';
is ('abc' but R, 1).grep(/r/).elems, 1, '... and for the Str of a role';
is ('abc' but Q, 1).grep(/a/).elems, 1, 'a role without a Str changes nothing';
ok ('abc' but '3', 'x') ~~ /a/, 'a list on the left of ~~ searches the string itself';

# A Range runs up to the string mixed into its end
is ('a' .. ('c' but 'b')).list.join, 'ab', 'the end of a Range';
is ('a' .. ('c' but '3')).elems, 0, '... that comes before its beginning';
is ('a' .. ('c' but Q)).list.join, 'abc', '... with a role';
is ('a' .. ('c' but 'b')).max.substr(0), 'c', '... and .max is the end as written';
is (('a' but 'z') .. 'd').list.join, 'abcd', 'the beginning is the string itself';
is ('a' ... ('c' but 'b')).join, 'abc', 'a sequence ends at the string itself';
is ('a' ..^ ('c' but 'b')).list.join, 'a', 'an excluded end';

# ... only from one character to another
is ('a' .. ('abc' but '3')).elems, 1, 'a longer end is the string itself';
is ('a' .. ('abc' but 'z')).elems, 1, '... whatever is mixed in';
is ('a' .. ('c' but 'abc')).elems, 1, 'a longer string mixed into one character';
is ('a' .. ('e' but 'c')).list.join, 'abc', 'one character mixed into another';
is ('1' .. ('5' but '3')).list.join, '123', '... also for digits';
is ('a' ^.. ('e' but 'c')).list.join, 'bc', '... and with an excluded beginning';
throws-like { (1 .. ('abc' but '3')).elems }, X::Str::Numeric,
    'a Range from a number reads the string itself';
is (1 .. ('5' but '3')).elems, 5, '... as its number';
