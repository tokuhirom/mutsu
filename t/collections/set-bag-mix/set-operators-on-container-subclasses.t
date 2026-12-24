use Test;

# Verified against rakudo 2026.11.
# An instance of a subclass of a built-in container is the container it holds
# to a set operator, and a subclass of Set, Bag or Mix is a value type.

plan 49;

class S is Set {}
class SH is SetHash {}
class B is Bag {}
class BH is BagHash {}
class M is Mix {}
class MH is MixHash {}
class H is Hash {}
class P is Map {}
class A is Array {}
class L is List {}

for S, SH, B, BH, M, MH -> \type {
    ok 1 (elem) type.new(1, 2), "(elem) reads the elements of a {type.^name}";
    nok 3 ∈ type.new(1, 2), "∈ on a {type.^name}, no such element";
    ok type.new(1, 2) (>=) set(1), "(>=) reads the elements of a {type.^name}";
}
ok S.new(1, 2) (cont) 2, '(cont) on a Set subclass';
ok S.new(1) (<=) set(1, 2), '(<=) on a Set subclass';
ok S.new(1) (<) set(1, 2), '(<) on a Set subclass';
nok B.new(1, 1) (<=) bag(1), '(<=) compares the counts of a Bag subclass';

my $h = H.new;
$h<a> = 1;
$h<no> = 0;
ok 'a' (elem) $h, '(elem) reads the keys of a Hash subclass';
nok 'no' (elem) $h, 'a key with a false value is no element';
is-deeply $h (|) <b>.Set, set(<a b>), '(|) reads the keys of a Hash subclass';
my %h is H;
%h<a> = 1;
ok 'a' ∈ %h, 'a hash variable of a Hash subclass';
ok 'a' (elem) P.new((a => 1)), '(elem) reads the keys of a Map subclass';
ok 1 (elem) A.new(1, 2), '(elem) reads an Array subclass';
ok L.new(1, 2) (>=) (1,).Set, '(>=) reads a List subclass';

class I does Iterable { method iterator { (1, 2).iterator } }
my $i = I.new;
ok $i (elem) set($i), 'the element on the left stays the object';
ok 1 (elem) $i, 'the collection is iterated';

is S.new(1).raku, 'S.new(1)', '.raku of a Set subclass';
is S.new.raku, 'S.new()', '.raku of an empty Set subclass';
is SH.new('a.b').raku, 'SH.new("a.b")', '.raku of a SetHash subclass';
is B.new(1, 1).raku, '(1=>2).B', '.raku of a Bag subclass';
is M.new.raku, '().M', '.raku of an empty Mix subclass';

ok S.new(1) === S.new(1), 'equal Set subclass instances are identical';
nok S.new(1) === S.new(2), 'different elements, different identity';
nok S.new(1) === set(1), 'the class is part of the identity';
nok SH.new(1) === SH.new(1), 'a SetHash subclass is an object';
is set(B.new(1), B.new(1)).elems, 1, 'equal Bag subclass instances are one element';
my %o{Any};
%o{S.new(1)} = 5;
is %o{S.new(1)}, 5, 'a Set subclass instance as an object-hash key';
is S.new(1).WHICH.^name, 'ValueObjAt', '.WHICH of a Set subclass';

ok S.new(1) ~~ set(1), 'a Set subclass smartmatches an equal Set';
ok B.new(1) ~~ bag(1), 'a Bag subclass smartmatches an equal Bag';
nok B.new(1, 1) ~~ bag(1), 'other counts do not match';
ok S.new(1) ~~ SH.new(1), 'two subclasses are compared by their elements';
isa-ok S.new(1, 2) (-) set(1), S, '(-) answers an instance of the subclass';
is set(set(1), set("1")).elems, 2, 'an Int and a Str element make different Sets';
