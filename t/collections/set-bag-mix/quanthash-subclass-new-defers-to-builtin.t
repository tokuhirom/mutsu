use Test;

# A user `new` of a QuantHash subclass that `callwith`s / `nextwith`s reaches
# the QuantHash's own `new`, which takes the elements positionally (Clifford's
# `class MultiVector is Mix` with `multi method new(Str $)` that `callwith`s
# an Int). It used to reach `Mu.new` and die with "Too many positionals".

plan 6;

class MV is Mix { multi method new(Str $s) { callwith 1 +< 2 } }
my $mv = MV.new("x");
isa-ok $mv, MV, 'callwith from a Mix subclass multi new builds the subclass';
is-deeply $mv.keys.List, (4,), '... with the element passed on';

class MB is Bag { multi method new(Str $s) { callwith $s.comb } }
my $mb = MB.new("aab");
is $mb<a>, 2, 'callwith from a Bag subclass multi new counts the elements';
is $mb<b>, 1, '... each of them';

class MS is Set { method new(*@a) { nextwith |@a, 'z' } }
is MS.new(<a b>).keys.sort.List, <a b z>, 'nextwith from a Set subclass new';

class MSH is SetHash { method new(*@a) { callwith |@a } }
is MSH.new(<p q>).keys.sort.List, <p q>, 'callwith from a SetHash subclass new';
