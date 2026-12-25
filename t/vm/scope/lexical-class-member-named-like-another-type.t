use Test;

# In the methods of a `my class`, the name of a class declared inside it is
# that class, whatever type of the program or the core has the name (#23902).

plan 9;

my class Shelf {
    class Iterable { method where-from { 'shelf' } }
    has Iterable $.held;
    method take(Iterable $x) { $x.where-from }
    method make { Iterable.new }
    method variable { my Iterable $q = Iterable.new; $q.where-from }
    method array { my Iterable @l = Iterable.new; @l[0].where-from }
    method returned(--> Iterable) { Iterable.new }
    method matches { (5 ~~ Iterable, Iterable.new ~~ Iterable) }
}
is Shelf.new.take(Shelf.new.make), 'shelf', 'a parameter';
is Shelf.variable, 'shelf', 'a variable';
is Shelf.array, 'shelf', 'the elements of an array';
is Shelf.returned.where-from, 'shelf', 'a return type';
is-deeply Shelf.matches, (False, True), 'a smartmatch';
is Shelf.new(held => Shelf.make).held.where-from, 'shelf', 'an attribute';
dies-ok { Shelf.new.take((1, 2)) }, 'a value of the core type is refused';

class Frog { method where-from { 'outer' } }
my class Forest {
    class Frog { method where-from { 'forest' } }
    method take(Frog $x) { $x.where-from }
    method make { Frog.new }
}
is Forest.take(Forest.make), 'forest', 'a type of the program does not hide it';
sub outside(Frog $x) { $x.where-from }
is outside(Frog.new), 'outer', 'outside the class the name is the outer type';
