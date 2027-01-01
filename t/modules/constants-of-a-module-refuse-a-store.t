use lib $?FILE.IO.parent(2).child("lib");
use Test;
use ConstStoreInFile;

# An assignment to a constant of a file or package whose body has ended goes to
# the value it was bound to: refused, or `STORE`d into (#26074).

plan 18;

my $refused = /'Cannot modify an immutable Int (4)'/;

throws-like { store-b() }, X::Assignment::RO, message => $refused, "constant of a loaded file";
throws-like { add-b() }, X::Assignment::RO, message => $refused, "with +=";
is read-b(), 4, "which keeps its value";
is-deeply store-l(), [7, 8], "a constant Array takes the store";

module K {
    constant B = 4;
    constant L = (1, 2);
    constant A = [4];
    constant H = {a => 1};
    my constant P = 4;
    class O { has $.v; method STORE(\v) { $!v = v[0] } }
    constant OBJ = O.new;
    our sub plain { B = 5 }
    our sub add { B += 5 }
    our sub parens { (B) = 5 }
    our sub closure { -> { B = 5 }() }
    our sub private { P = 5 }
    our sub list { L = 5 }
    our sub array { A = 5, 6; A }
    our sub hash { H = b => 2; H }
    our sub object { OBJ = 9, 8; OBJ.v }
    our sub own-term { my $x = 1; my \B = $x; B = 5; $x }
    our sub parameter(\B) { B = 5 }
    our sub read { B }
}

throws-like { K::plain() }, X::Assignment::RO, message => $refused, "constant of a module block";
throws-like { K::add() }, X::Assignment::RO, message => $refused, "with +=";
throws-like { K::parens() }, X::Assignment::RO, message => $refused, "in parentheses";
throws-like { K::closure() }, X::Assignment::RO, message => $refused, "in a closure";
throws-like { K::private() }, X::Assignment::RO, message => $refused, "a `my constant`";
dies-ok { K::list() }, "a List of values";
is K::read(), 4, "the constant keeps its value";
is-deeply K::array(), [5, 6], "an Array takes the store";
is-deeply K::A, [5, 6], "for every reader";
is-deeply K::hash(), {b => 2}, "so does a Hash";
is K::object(), 9, "and an object with a STORE of its own";
is K::own-term(), 5, "a term of the routine is assigned instead";
my $y = 3;
K::parameter($y);
is $y, 5, "and so is a parameter";

class C { constant B = 4; method m { B = 5 } }
throws-like { C.m }, X::Assignment::RO, message => $refused, "constant of a class";
