use v6;
use Test;

# `(-)` with a type object on the right is the difference of two Sets,
# whatever kind of QuantHash the left operand is (#24535).

plan 18;

is-deeply bag("a", "a") (-) Int, set("a"), 'a Bag';
is-deeply mix("a") (-) Int, set("a"), 'a Mix';
is-deeply BagHash.new("a") (-) Int, set("a"), 'a BagHash';
is-deeply SetHash.new("a") (-) Int, set("a"), 'a SetHash gives a Set';
is-deeply bag(Int, Int, 1) (-) Int, set(1), 'the type object itself is taken away';
is-deeply bag("a", "a") ∖ Str, set("a"), 'the Unicode spelling';
is-deeply ([(-)] bag("a", "a"), Int), set("a"), 'a reduction';
is-deeply infix:<(-)>(bag("a", "a"), Int), set("a"), 'the function form';
is-deeply bag("a", "a") (-) "a", bag("a"), 'a defined value keeps the Bag';
is-deeply bag("a", "a") (+) Int, bag("a", "a", Int), 'another operator keeps the Bag';

# Three or more operands are one call of the operator, not a fold of pairs.
subtest 'a chain of (^)' => {
    plan 5;
    is-deeply bag("a", "a") (^) "a" (^) "a", bag("a"), 'the two largest weights';
    is-deeply bag("a", "a") ⊖ "a" ⊖ "a", bag("a"), 'the Unicode spelling';
    is-deeply (bag("a", "a") (^) "a") (^) "a", bag(), 'parentheses make a pair';
    is-deeply SetHash.new("a") (^) "a" (^) "c", SetHash.new("c"), 'the first operand decides if it is mutable';
    is-deeply (1, 2) (^) (2, 3) (^) (3, 4, 1), set(4), 'lists';
}

subtest 'a chain of (-)' => {
    plan 5;
    is-deeply bag("a", "a") (-) "a" (-) Str, bag("a"), 'a type object among the operands';
    is-deeply (set("a") (-) bag("b") (-) mix("c")).pairs.sort(*.key).List,
        (:a(1), :b(-1), :c(-1)), 'every operand is read at the highest level';
    is-deeply SetHash.new("a") (-) BagHash.new("a", "a") (-) Str, BagHash.new, 'a mutable chain';
    is-deeply (1, 2, 3) (-) 1 (-) 2, set(3), 'lists';
    throws-like { 1 (-) (1..*) (-) 2 }, X::Cannot::Lazy, 'a lazy list';
}

{
    my @operands = SetHash.new("a"), "a", "c";
    is-deeply ([(^)] @operands), SetHash.new("c"), 'a reduction keeps the first operand mutable';
    is-deeply infix:<(^)>(|@operands), SetHash.new("c"), 'the function form too';
    is-deeply ([(-)] MixHash.new("a"), "b", Str).^name, 'MixHash', '[(-)] of a MixHash';
    is-deeply infix:<(-)>(MixHash.new("a"), "b", Str).^name, 'MixHash', 'infix:<(-)> of a MixHash';
}

{
    my class Bagged is Bag { }
    my @types = ([(|)] Bagged.new("a"), "b", "c"), ([(-)] Bagged.new("a"), "b", "c"),
        (Bagged.new("a") (-) "b" (-) "c");
    is @types.map(*.^name), <Bagged Bag Bag>, 'a subclass is kept by (|) and left by (-)';
    my @typed = ([(|)] SetHash[Str].new("a"), "b", "c"), (SetHash[Str].new("a") (-) "b" (-) "c");
    is @typed.map(*.^name), ("SetHash[Str]", "Set"), 'an element type likewise';
}
