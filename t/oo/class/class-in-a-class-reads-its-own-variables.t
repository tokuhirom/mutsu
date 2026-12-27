use Test;

# A class nested in another package reads its own `our` variables, not the
# same-named ones of the package around it (#25054).

plan 16;

class A {
    our $x = 1;
    our @l = 1;
    our %h = a => 1;
    class B {
        our $x = 2;
        our @l = 2, 3;
        our %h = a => 2;
        has $.y = $x;
        has $.package = $?PACKAGE.^name;
        method x { $x }
        method set($to) { $x = $to }
        method l { @l.elems }
        method h { %h<a> }
        method block { my $c = { $x }; $c() }
        method eval { EVAL q[$x] }
        class C { method x { $x } }
    }
    class Plain { method x { $x } }
    method x { $x }
}
is A::B.x, 2, 'a scalar';
is A::B.l, 2, 'an array';
is A::B.h, 2, 'a hash';
is A::B.block, 2, 'a closure in the method';
is A::B.eval, 2, 'an EVAL in the method';
is A::B.new.y, 2, 'an attribute default';
is A::B.new.package, 'A::B', '$?PACKAGE in an attribute default';
is A::B::C.x, 2, 'a class one level further in';
is A::Plain.x, 1, 'a class without one of its own reads the outer one';
is A.x, 1, 'the outer class';
A::B.set(5);
is-deeply ($A::x, $A::B::x), (1, 5), 'a method writes its own';

class D {
    my $j = 4;
    my @k = 5, 6;
    has $.y = $j;
    has $.z = { $j + @k };
}
is D.new.y, 4, 'an attribute default reads a my variable of the body';
is D.new.z.(), 6, 'and so does a block in one';

role R[$p] {
    my $m = 6;
    has $.y = $p;
    has $.z = $m;
}
class E does R[7] { }
is E.new.y, 7, 'the default of a role attribute reads a parameter';
is E.new.z, 6, 'and a variable of the role body';
is (0 but R[8]).y, 8, 'also when the role is mixed into a value';
