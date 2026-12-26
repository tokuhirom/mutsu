use Test;

# `(my %x is SetHash = LIST)` as part of an expression takes the elements of
# the list, as the statement does, and not its pairs of keys and values.

plan 11;

my $words = <a foo a a b foo>;

my $i = (my %s is SetHash = $words.list);
is-deeply $i.keys.sort.List, <a b foo>, 'a SetHash assigned on';
is-deeply %s.keys.sort.List, <a b foo>, 'and the variable itself';
is (1 ?? (my %b is BagHash = $words.list) !! 0)<a>, 3, 'a BagHash in a ternary';
is (my %m is MixHash = $words.list)<foo>, 2, 'a MixHash';
is (my %set is Set = <a b c d>).elems, 4, 'a Set';
is (my %bag is Bag = <a a b>).total, 3, 'a Bag';
is (my %mix is Mix = (a => 1.5, b => 2)).total, 3.5, 'a Mix from pairs';
sub count(%h) { %h.elems }
is count(my %arg is SetHash = <a b c>), 3, 'an argument';
is (do { my %last is SetHash = <a b c> }).elems, 3, 'the value of a do block';
sub made { (my %x is SetHash = <a b a>) }
is made().elems, 2, 'the value of a sub';
is (my %none is SetHash).elems, 0, 'without an initializer';
