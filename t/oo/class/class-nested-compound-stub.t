use Test;

# A stub of a compound name declared inside package `A` (`class A::B { ... }`)
# is completed by the top-level `class A::B`; the stub does not replace the
# definition (#20524).

plan 4;

class Gen {
    method go() {
        class Gen::Table { ... };
        Gen::Table.new(1, 2).sum
    }
}
class Gen::Table {
    has @.a;
    method new(*@a) { self.bless(a => @a) }
    method sum { [+] @!a }
}
is Gen.go, 3, 'a stub in a method body calls the definition\'s custom new';
is Gen::Table.new(4, 5).sum, 9, 'the definition at the top level';

class A { class A::B { ... } }
class A::B { method x { 5 } }
is A::B.x, 5, 'a stub in a class body is completed by the top-level definition';
ok A::B.HOW.^name.contains('ClassHOW'), 'the completed stub is a class';
