use Test;

# `$b<k>++` and the other increment forms on an instance of a user QuantHash
# subclass step the weight in the instance's own storage, as an element
# assignment does (#21569).

plan 9;

class B is BagHash { }
my $b = B.new('a', 'a');
$b<a>++;
is $b<a>, 3, 'postfix ++ steps the weight';
$b<c> = 3;
is-deeply $b.Bag, bag(<a a a c c c>), 'an assignment afterwards keeps it';
is $b<a>++, 3, 'postfix ++ answers the old weight';
is ++$b<a>, 5, 'prefix ++ answers the new weight';
is $b<a>--, 5, 'postfix -- answers the old weight';
is --$b<a>, 3, 'prefix -- answers the new weight';
$b<z>++;
$b<z>--;
is-deeply $b.Bag, bag(<a a a c c c>), 'a weight stepped back to zero removes the key';

class M is MixHash { }
my $m = M.new('x');
$m<x>++;
is $m<x>, 2, 'a MixHash subclass too';

class S is SetHash { }
my $s = S.new('q');
$s<r>++;
ok $s<r>, 'a SetHash subclass gains the element';
