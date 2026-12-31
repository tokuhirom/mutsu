use Test;

# The type parameter of a role or a routine is no use of a class that a later
# statement declares under the same name.

plan 5;

role P[::T] {
    method t { T.^name }
    my class C { method t { T.^name } }
    method c { C.new.t }
}
sub f(::T $x) { T.^name }
sub d(::T:D $x) { T.^name }

class T { }
class A does P[Int] { }

is A.new.t, 'Int', 'in a method of a role';
is A.new.c, 'Int', 'in a class of its body';
is f('a'), 'Str', 'in a sub';
is d(2.5), 'Rat', 'with a smiley';
is T.^name, 'T', 'the class';
