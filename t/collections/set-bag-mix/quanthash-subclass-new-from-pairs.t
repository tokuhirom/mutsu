use Test;

# `new-from-pairs` on a user subclass of a QuantHash type builds the base's
# QuantHash from the pairs and answers an instance of the subclass (#21579).

plan 7;

class M is MixHash { }
my $m = M.new-from-pairs('x' => 0.5);
isa-ok $m, M, 'a MixHash subclass answers its own type';
is $m<x>, 0.5, '... with the weight the pair gave';

class B is BagHash { }
my $b = B.new-from-pairs('x' => 2, 'y' => 1);
isa-ok $b, B, 'a BagHash subclass answers its own type';
is-deeply $b.Bag, bag(<x x y>), '... with the counts the pairs gave';

class S is SetHash { }
is-deeply S.new-from-pairs('x' => True, 'z' => False).Set, set(<x>), 'a SetHash subclass keeps the true keys';

class FB is Bag { }
my $fb = FB.new-from-pairs('a' => 3);
isa-ok $fb, FB, 'an immutable Bag subclass too';
is $fb<a>, 3, '... with its count';
