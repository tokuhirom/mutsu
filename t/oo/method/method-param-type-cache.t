use Test;

# A method whose typed parameters name nothing an activation binds resolves
# each constraint, and its type-check memo key, once per registry generation
# and owner (ADR-21102 extended to parameters). Every answer must stay what a
# fresh check gives.

plan 18;

class Node { }
class Leaf is Node { }
class Other { }

class Holder {
    method take(Node $n) { $n.^name }
    method take-d(Node:D $n) { 'defined' }
}

{
    my $h = Holder.new;
    is $h.take(Node.new), 'Node', 'a typed parameter accepts its type';
    is $h.take(Leaf.new), 'Leaf', 'and a subclass, from the cache';
    throws-like { $h.take(Other.new) }, X::TypeCheck::Binding, 'a refused argument dies';
    throws-like { $h.take(Other.new) }, X::TypeCheck::Binding, 'and dies again';
    is $h.take(Node), 'Node', 'a type object passes Node';
    throws-like { $h.take-d(Node) }, Exception, 'a type object fails Node:D';
    is $h.take-d(Node.new), 'defined', 'an instance passes Node:D';
}

# A role method's parameter under two owners.
role Taker { method grab(Taker $x) { $x.^name } }
class A does Taker { }
class B does Taker { }
is A.new.grab(B.new), 'B', 'role method parameter under the first owner';
is B.new.grab(A.new), 'A', 'and under the second';

# Same-named lexical classes in two scopes.
{
    my class Tag { }
    my class C1 { method t(Tag $t) { 'one' } }
    is C1.new.t(Tag.new), 'one', 'a lexical parameter type in one scope';
}
{
    my class Tag { }
    my class C2 { method t(Tag $t) { 'two' } }
    is C2.new.t(Tag.new), 'two', 'a same-named lexical type in another scope';
}

# A constant alias names its target.
constant Alias = Node;
class E { method a(Alias $x) { 'aliased' } }
is E.new.a(Leaf.new), 'aliased', 'a constant alias parameter type accepts its target';

# A subset with a where clause is still checked per value.
subset Small of Int where * < 10;
class S { method s(Small $x) { $x } }
is S.new.s(3), 3, 'a subset parameter accepts a matching value';
throws-like { S.new.s(30) }, X::TypeCheck::Binding, 'and refuses one its where rejects';

# A type-only parameter naming an enum value.
enum Store <Fridge Shelf>;
class T { multi method put(Fridge) { 'cold' }; multi method put(Shelf) { 'warm' } }
is T.new.put(Fridge), 'cold', 'a type-only enum-value parameter';
is T.new.put(Shelf), 'warm', 'and its sibling';

# A capture of the method's own signature follows each call.
class Cap { method same(::T $a, T $b) { 'same' } }
is Cap.same(1, 2), 'same', 'a captured parameter type, first call';
throws-like { Cap.same(1, 'x') }, X::TypeCheck::Binding,
    'the capture is per call, not cached';
