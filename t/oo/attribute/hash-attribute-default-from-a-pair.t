use Test;

plan 17;

# A `%` attribute whose default is one pair holds the pair's value, not the
# variable that the pair was made with.
my $low = 4;
my $EPS = 4;
my @list = 1, 2;
class K {
    has %.low = k => $low;
    has %.cap = k => $EPS;
    has %.colon = :$low;
    has %.key = 500 => $low;
    has %.list = k => @list;
    has $.pair = k => $low;
}
my $k = K.new;
$k.low<k> = 9;
is $low, 4, 'an element is assigned';
is $k.low<k>, 9, '... in the attribute';
$k.cap<k> = 9;
is $EPS, 4, 'a capitalized variable';
$k.colon<low> = 9;
is $low, 4, '`:$low`';
$k.key<500> = 9;
is $low, 4, 'a key that is no word';
$k = K.new;
$low = $EPS = 7;
is $k.low<k>, 4, 'the variable changes later';
is $k.cap<k>, 4, '... the capitalized one';
is $k.colon<low>, 4, '... and `:$low`';
is K.new.low<k>, 7, 'a new object has the new value';
is $k.pair.value, 7, 'a `$` attribute keeps the pair with its variable';
is $k.list.elems, 1, 'an array as the value';
is-deeply $k.list<k>, [1, 2], '... is one element';
$k.list<k>.push: 3;
is @list.elems, 3, '... and the same array';

role R { has %.h = k => $low }
class C does R { }
my $c = C.new;
$c.h<k> = 9;
is $low, 7, 'an attribute of a role';

class A { has %.h is rw }
my $a = A.new(h => (k => $low));
$a.h<k> = 9;
is $low, 7, 'a pair given to `new`';
$a.h = k => $low;
$a.h<k> = 9;
is $low, 7, 'a pair assigned to the attribute';
class T { has %.h; submethod TWEAK { %!h = k => $low } }
T.new.h<k> = 9;
is $low, 7, 'a pair assigned in `TWEAK`';
