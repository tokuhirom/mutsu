use Test;

# `self` and the attributes in an `our method` or `my method` that names its
# invocant, when the method is called as a function (#23895).

plan 14;

class A {
    has $.v = 7;
    has @.l = 1, 2;
    our method both(Int $s: $x) { "$s {self} $x" }
    our method term(\s: $x) { s + self + $x }
    our method typed(Int:D: $x) { self + $x }
    our method accessor($s: $x) { self.v + $s.v + $x }
    our method attribute($s: ) { $!v }
    our method public($s: ) { $.v }
    our method array($s: ) { @!l.push(3); @!l.elems }
    our method store($s: ) { $!v = 9; $s.v }
    our method closure($s: ) { my $b = { self.v + $!v }; $b() }
    my method lexical($s: $x) { $!v + self.v + $x }
    method call-lexical { lexical(self, 1) }
    method other {
        my method inner($s: ) { $!v }
        inner(A.new(v => 1))
    }
    method literal {
        my $m = method ($s: $x) { self.v + $!v + $x };
        A.new(v => 1).$m(5)
    }
}

is A::<&both>(5, 3), '5 5 3', 'a scalar invocant';
is A::<&term>(5, 3), 13, 'a sigilless one';
is A::<&typed>(5, 3), 8, 'a type alone';
is A::<&accessor>(A.new, 1), 15, 'an accessor through self';
is A::<&attribute>(A.new), 7, 'an attribute';
is A::<&public>(A.new(v => 4)), 4, 'a public one';
is A::<&array>(A.new), 3, 'an array attribute';
is A::<&store>(A.new), 9, 'an attribute that is assigned';
is A::<&closure>(A.new), 14, 'a closure in the body';
is A.new.call-lexical, 15, 'a my method';
is A.new.other, 1, 'its own invocant, not the one of the method around it';
is A.new.literal, 7, 'a method literal';
is A::<&both>(5, 4), '5 5 4', 'and again on a repeated call';

class B { }
use MONKEY-TYPING;
augment class B { our method m($s: $x) { "$s {self} $x" } }
is B::<&m>(5, 3), '5 5 3', 'an our method an augment adds';
