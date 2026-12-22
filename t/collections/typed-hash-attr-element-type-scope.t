use Test;

# The element type of a typed `%` attribute means what the scope that
# declares the class binds it to (ADR-21102 Amendment 1).

# Self-reference, package class.
class Node {
    has Node %.children;
    method set(%ch) { %!children = %ch; self }
}
my $leaf = Node.new;
ok Node.new.set({ a => $leaf }).children<a> === $leaf, 'package class: store of its own type';
for ^3 { Node.new.set({ a => $leaf }) }
throws-like { Node.new.set({ a => 42 }) }, X::TypeCheck, 'package class: wrong element still refused after memo hits';
ok Node.new(children => { b => $leaf }).children<b> === $leaf, 'package class: .new checks the element';
throws-like { Node.new(children => { b => 1 }) }, X::TypeCheck, 'package class: .new refuses a wrong element';

# Self-reference, lexical class declared in a routine.
sub make-routine-class() {
    my class RNode {
        has RNode %.kids;
        method set(%k) { %!kids = %k; self }
    }
    RNode
}
my $R = make-routine-class();
my $r = $R.new;
ok $R.new.set({ x => $r }).kids<x> === $r, 'routine-scoped lexical class: store of its own type';
ok $R.new(kids => { x => $r }).kids<x> === $r, 'routine-scoped lexical class: .new of its own type';
throws-like { $R.new.set({ x => Node.new }) }, X::TypeCheck, 'routine-scoped lexical class: other class refused';

# Self-reference, lexical class in a block.
{
    my class BNode {
        has BNode %.kids;
        method set(%k) { %!kids = %k; self }
    }
    my $b = BNode.new;
    ok BNode.new.set({ y => $b }).kids<y> === $b, 'block-scoped lexical class: store of its own type';
    throws-like { BNode.new.set({ y => Node.new }) }, X::TypeCheck, 'block-scoped lexical class: other class refused';
}

# A same-named type in an inner block of the storing method.
class Item { }
class Holder {
    has Item %.items;
    method set(%i) { %!items = %i; self }
}
# A same-named type in the scope that calls .new.
sub construct-with-local() {
    my class Item { }
    Holder.new(items => { a => Item.new })
}
throws-like { construct-with-local() }, X::TypeCheck,
    'the caller of .new binding the name to another type does not change the check';
sub construct-with-outer() {
    my $declared = Item;
    my class Item { }
    Holder.new(items => { a => $declared.new })
}
ok construct-with-outer().items<a> ~~ Item, 'the caller of .new can still pass the declared type';

# Two lexical classes of one spelling are two types.
my ($L1, $L2);
{ my class LNode { has LNode %.kids; method set(%k) { %!kids = %k; self } }; $L1 = LNode; }
{ my class LNode { has LNode %.kids; method set(%k) { %!kids = %k; self } }; $L2 = LNode; }
throws-like { $L2.new.set({ x => $L1.new }) }, X::TypeCheck,
    'same-named lexical class from another block refused (store)';
throws-like { $L2.new(kids => { x => $L1.new }) }, X::TypeCheck,
    'same-named lexical class from another block refused (.new)';
ok $L2.new.set({ x => $L2.new }).kids<x> ~~ $L2, 'its own lexical class accepted';

done-testing;
