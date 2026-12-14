use Test;

# A method whose `--> T` names nothing an activation binds resolves its
# return spec once per registry generation and owner, and checks its result
# through the type-check memo (ADR-21102, the method half). Every answer
# below must stay what a fresh resolution gives.

plan 18;

class Node { has $.v }
class Other { }

class Box {
    has $.payload;
    method node(--> Node) { $!payload }
    method node-d(--> Node:D) { $!payload }
}

# The same method, repeatedly, accepting and refusing.
{
    my $ok = Box.new(payload => Node.new(v => 1));
    is $ok.node.v, 1, 'a typed return is accepted';
    is $ok.node.v, 1, 'and accepted again from the cache';
    my $bad = Box.new(payload => Other.new);
    throws-like { $bad.node }, X::TypeCheck::Return, 'a refused value still dies';
    throws-like { $bad.node }, X::TypeCheck::Return, 'and dies again after a cached call';
    is Box.new(payload => Node).node.^name, 'Node', 'a type object passes --> Node';
    throws-like { Box.new(payload => Node).node-d }, X::TypeCheck::Return,
        'a type object fails --> Node:D';
}

# A role method composed into two classes is called with each class as its
# owner; the cache answers each of them correctly.
role Maker { method make(--> Maker) { self } }
class A does Maker { }
class B does Maker { }
{
    isa-ok A.new.make, A, 'role method under the first class';
    isa-ok B.new.make, B, 'role method under the second class';
    isa-ok A.new.make, A, 'first class again after the second';
}

# A lexical class of the same name in two scopes.
{
    my class Tag { }
    my class C1 { method t(--> Tag) { Tag.new } }
    isa-ok C1.new.t, Tag, 'lexical return type in one scope';
}
{
    my class Tag { }
    my class C2 { method t(--> Tag) { Tag.new } }
    isa-ok C2.new.t, Tag, 'a same-named lexical type in another scope';
}

# Definite returns.
class D {
    method answer(--> 42) { my $x = 'ignored' }
    method nothing(--> Nil) { my $x = 'ignored' }
}
is D.new.answer, 42, 'a definite return yields its value';
is D.new.answer, 42, 'and again';
is D.new.nothing, Nil, 'a --> Nil method yields Nil';

# A constant alias names its target.
constant Alias = Node;
class E { method a(--> Alias) { Node.new(v => 7) } }
is E.new.a.v, 7, 'a constant alias return type accepts its target';

# A parametric role's capture stays per activation.
role R[::T] { method get($x --> T) { $x } }
class RI does R[Int] { }
throws-like { RI.new.get('str') }, X::TypeCheck::Return,
    'a type capture in the return spec is checked per role instance';

# A capture of the method's own signature follows each call's argument.
class Cap { method id(::T $x --> T) { $x } }
is Cap.id(5), 5, 'a capture of the own signature, first type';
is Cap.id("s"), 's', 'and a second type on the next call';
