use Test;

# An `@x`/`%x` parameter of a type the program declares.
plan 30;

class Node { has $.v is rw = 0 }
class Leaf is Node { }
role Named { }
my Node @n; @n.push(Node.new(v => $_)) for 1, 2;
my Node %h; %h<a> = Node.new(v => 5);
my Leaf @l; @l.push(Leaf.new(v => 7));

sub f(Node @x) { @x.map(*.v).sum }
is f(@n), 3, 'an array of the class';
is (f(@n) for ^30).sum, 90, '... on every call';
is f(@l), 7, 'an array of a subclass';
is f(@n), 3, '... and one of the class after it';
dies-ok { &f([Node.new]) }, 'an untyped array does not bind';
dies-ok { &f(%h) }, '... nor a hash';
dies-ok { &f(@n, 1) }, '... nor one argument too many';
sub g(Node %x) { %x<a>.v }
is g(%h), 5, 'a hash of the class';
sub st(Node @x) { @x[0].v = 9; @x.push(Node.new(v => 1)) }
st(@n);
is @n.map(*.v).join(' '), '9 2 1', 'a store reaches the caller';
sub bad(Node @x) { @x.push('no') }
throws-like { bad(@n) }, X::TypeCheck, 'a store of another type dies';
sub of(Node @x) { @x.of.^name ~ ' ' ~ @x.^name }
is of(@n), 'Node Array[Node]', '.of and the name of the type';
sub nm(Node :@x, :$y = 1) { @x.elems + $y }
is nm(x => @n), 4, 'a named one';
is nm(x => @n, y => 5), 8, '... beside another';

# The same spelling, another type.
sub outer-type(Node @x) { 'outer' }
{
    my class Node { }
    my Node @own; @own.push(Node.new);
    dies-ok { &outer-type(@own) }, 'an array of a class of the same name inside does not bind';
    my sub inner(Node @x) { 'inner' }
    is inner(@own), 'inner', '... but to the parameter written beside it';
    is inner(@own), 'inner', '... again';
    dies-ok { &inner(@n) }, '... which does not take one of the outer class';
}
is outer-type(@n), 'outer', 'and the outer one takes its own';

module M {
    my class Node { has $.w }
    our class Pub { has $.w }
    our sub mk { my Node @a; @a.push(Node.new(w => 1)); @a }
    our sub mp { my Pub @a; @a.push(Pub.new(w => 2)); @a }
    our sub take(Node @x) { @x[0].w }
    our sub takep(Pub @x) { @x[0].w }
}
is M::take(M::mk()), 1, 'a lexical class of a module';
is M::take(M::mk()), 1, '... again';
is M::takep(M::mp()), 2, 'a package class of a module';
dies-ok { &M::take(@n) }, '... an array of a class of the same name outside does not bind';
sub q(M::Pub @x) { @x.elems }
is q(M::mp()), 1, 'a qualified name';

my Named @r; @r.push(Node.new but Named);
sub rl(Named @x) { @x.elems }
is rl(@r), 1, 'an array of a role';
enum Color <Red Green>;
my Color @c = Red, Green;
sub en(Color @x) { @x[1].value }
is en(@c), 1, 'an array of an enum';
sub dn(Node:D @x) { @x.elems }
is dn(@n), 3, 'an array of the class binds to Node:D @x';

multi mm(Node @x) { 'Node' }
multi mm(Named @x) { 'Named' }
multi mm(@x) { 'any' }
is (mm(@n), mm(@r), mm([1])).join(' '), 'Node Named any', 'a multi chooses by the class';
class T {
    has Node @.a = Node.new(v => 3),;
    method m(Node @x) { @x[0].v }
    method own { self.m(@!a) }
}
is T.new.own + T.new.own, 6, 'in a method';
sub cl(Node @x) { my &c = { @x.elems }; c() }
is cl(@n), 3, 'captured by a closure';
{
    sub per($k) { my class Loc { has $.z = $k }; my sub t(Loc @x) { @x[0].z }; my Loc @a; @a.push(Loc.new); t(@a) }
    is per(1) + per(2), 3, 'a class of a routine body';
}
