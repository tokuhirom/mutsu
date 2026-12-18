use Test;

# A method of a top-level class resolves a bare type word in the scope it
# was written in: a calling block's `my class` of the same name is not it
# (#22680).

plan 9;

class Node { method kind { 'node' } }
class K { method ty($x) { Node } }
my $k = K.new;

is (^3).map({ $k.ty($_).^name }).join(','), 'Node,Node,Node',
    'the bare type word names the package class';
{
    my class Node { method kind { 'inner' } }
    is (^3).map({ $k.ty($_).kind }).join(','), 'node,node,node',
        "a calling block's my class does not leak into the method";
    is Node.kind, 'inner', 'the block itself still sees its own my class';
}
is $k.ty(0).kind, 'node', 'after the block the method still answers the package class';

use MONKEY-TYPING;
augment class Node { method extra { 'x' } }
is (^3).map({ $k.ty($_).extra }).join(','), 'x,x,x',
    'an augment after the block reaches the class the method names';

# The same through an intermediate sub, and for a class declared inside the
# block, whose methods do see the block's my class.
class L { method ty { Node } }
sub via() { L.ty.kind }
{
    my class Node { method kind { 'inner' } }
    is via(), 'node', 'a sub between the block and the method changes nothing';
}
{
    my class Inner { method k { 'inner' } }
    class B { method t { Inner.k } }
    is B.t, 'inner', "a class declared in the block sees the block's my class";
}

# A method that looks names up by string does not see a calling block's my.
class R { method m { ::('$zz') // 'none' } }
{
    my $zz = 'leak';
    is R.m, 'none', "::('\$x') in a method does not read the caller's lexical";
}

# A top-level my class the method's scope declares stays visible.
my class Top { method k { 'top' } }
class A { method t { Top.k } }
{
    my class Top { method k { 'shadow' } }
    is A.t, 'top', "the method's own outer my class wins over a caller's";
}
