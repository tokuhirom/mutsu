use Test;

# An element of a BagHash holds the `.Int` of what is assigned, one of a
# MixHash its `.Real`, and the assignment answers what is stored (#24627).

plan 8;

subtest 'BagHash' => {
    plan 10;
    my $b = BagHash.new;
    is-deeply ($b<a> = <x y>), 2, 'a list is the number of its elements';
    is $b<a>, 2, '... which is stored';
    is-deeply ($b<a> = {x => 1, y => 2, z => 3}), 3, 'so is a Hash';
    is-deeply ($b<a> = "3"), 3, 'a Str is its number';
    is-deeply ($b<a> = 2.7), 2, 'a Rat is truncated';
    is-deeply ($b<a> = True), 1, 'True is 1';
    is-deeply $b.ASSIGN-KEY("a", <x y>), 2, 'ASSIGN-KEY';
    throws-like { $b<a> = (a => 3) }, X::Multi::NoMatch, 'a Pair has no Int';
    throws-like { $b<a> = Int }, X::Numeric::Uninitialized, 'a type object has none either';
    is $b<a>, 2, 'a refused value changes nothing';
}

subtest 'MixHash' => {
    plan 5;
    my $m = MixHash.new;
    is-deeply ($m<a> = <x y>), 2, 'a list is the number of its elements';
    is-deeply ($m<a> = "3.5"), 3.5, 'a Str is its number';
    is $m<a>, 3.5, '... which is stored';
    throws-like { $m<a> = (a => 3) }, X::Multi::NoMatch, 'a Pair has no Real';
    is-deeply ($m<a> = Nil), 0, 'Nil is 0';
}

subtest 'every way to reach the element' => {
    plan 7;
    my %b is BagHash;
    is-deeply (%b<a> = <x y>), 2, 'a % variable';
    my %h = x => BagHash.new;
    is-deeply (%h<x><a> = <x y>), 2, 'an element of a Hash';
    my @a = BagHash.new,;
    is-deeply (@a[0]<a> = "4"), 4, 'an element of an Array';
    my $deep = {a => {b => BagHash.new}};
    is-deeply ($deep<a><b><c> = "4"), 4, 'three levels';
    my class C { has $.b = BagHash.new }
    my $c = C.new;
    is-deeply ($c.b<a> = <x y>), 2, 'an attribute';
    my class D { has $.s = SetHash.new }
    is-deeply (D.new.s<a> = 5), True, '... which holds a SetHash';
    my BagHash $typed;
    $typed<a> = <x y>;
    is $typed<a>, 2, 'a typed variable without a value';
}

subtest 'STORE of one list' => {
    plan 5;
    my $b = BagHash.new("a");
    is-deeply $b.STORE(1..2), (1, 2).BagHash, 'a Range';
    is-deeply $b.STORE(<x y x>.Bag), <x y x>.BagHash, 'a Bag';
    is-deeply $b.STORE((x => "3")), ("x" xx 3).BagHash, 'a weight is a number';
    throws-like { $b.STORE((x => "q")) }, X::Str::Numeric, 'or refused';
    throws-like { $b.STORE(1..*) }, X::Cannot::Lazy, 'an endless list is refused';
}

subtest 'STORE of keys and weights' => {
    plan 3;
    is-deeply BagHash.new.STORE(<x y>, <1 2>), <x y y>.BagHash, 'BagHash';
    is-deeply MixHash.new.STORE(<x y>, (1.5, 2)), (x => 1.5, y => 2).MixHash, 'MixHash';
    is-deeply SetHash.new.STORE(<x y>, <1 0>), <x>.SetHash, 'SetHash';
}

subtest 'STORE of anything else' => {
    plan 5;
    my $s = SetHash.new("a");
    throws-like { $s.STORE(Int) }, X::Assignment::RO, 'a type object';
    throws-like { $s.STORE("x", "y", "z") }, X::Assignment::RO, 'three arguments';
    is-deeply $s, <a>.SetHash, 'nothing changed';
    my %b is BagHash = <a b>;
    throws-like { %b = Int }, X::Assignment::RO, 'assignment of a type object';
    is %b.elems, 2, 'nothing changed either';
}

subtest 'grab' => {
    plan 5;
    throws-like { SetHash.new("a").grab(1, 2) }, X::Multi::NoMatch, 'SetHash';
    throws-like { BagHash.new("a").grab(1, 2) }, X::Immutable, 'BagHash';
    throws-like { BagHash.new("a").grabpairs(1, 2) }, X::Multi::NoMatch, 'grabpairs';
    throws-like { BagHash.new("a").grabpairs(Int) }, X::Numeric::Uninitialized, 'no count';
    isa-ok MixHash.new("a").grab, Failure, 'a MixHash fails';
}

subtest 'a SetHash still answers the membership' => {
    plan 2;
    my $s = SetHash.new;
    is-deeply ($s<a> = 2), True, 'a true value';
    is-deeply ($s<a> = 0), False, 'a false one';
}
