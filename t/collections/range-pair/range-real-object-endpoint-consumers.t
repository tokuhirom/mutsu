use Test;

# A Range whose endpoint is a user object doing `Real` reads the object
# through its `.Bridge` in every consumer that lists or compares the range,
# and renders the object through its own `.raku` (#20925; iteration itself
# is #20783).

plan 16;

class EC does Real {
    has $.n;
    method Bridge() { $.n.Bridge }
}
my $l = EC.new(n => 2);

is (0..$l).raku, '0..EC.new(n => 2)', '.raku renders the endpoint object';
is (^$l).raku, '0..^EC.new(n => 2)', '.raku of ^$obj';
is (0..$l).gist, '0..EC.new(n => 2)', '.gist is the same text';
is (1, |(^$l)).raku, '(1, 0, 1)', 'a slip lists the elements';

my @a = ^$l;
is-deeply @a, [0, 1], 'list assignment';
my @b = 0..$l;
is @b.elems, 3, 'list assignment of an inclusive range';
my @c;
@c.push: |(^$l);
is-deeply @c, [0, 1], 'push of a slip';

is ([+] ^$l), 1, 'reduction';
is-deeply ([\+] ^$l).List, (0, 1), 'triangle reduction';
is-deeply (^$l Z <a b>).List, ((0, 'a'), (1, 'b')), 'zip';

is (^$l)[1], 1, 'positional index';
is-deeply (^$l)[^$l].List, (0, 1), 'the range as a slice index';

ok 1 ~~ ^$l, 'smartmatch accepts an element';
nok 5 ~~ ^$l, 'smartmatch rejects a value past the end';
ok (^$l).ACCEPTS(1), '.ACCEPTS method';
ok $l ~~ 0..$l, 'the end object is in an inclusive range';
