use Test;

# Code of a package or a class names a `my module In` or `my class In` declared
# in the same body by its short name, the routines and variables in it too.

plan 9;

my module A {
    my module In { our sub top { 3 }; our $v = 4 }
    our sub f { In::top() }
    our sub v { $In::v }
    our sub from-a-block { (1, 2).map({ In::top() + $_ }).List }
}
is A::f(), 3, 'a sub of a `my module` in a `my module`';
is A::v(), 4, 'a variable of it';
is A::from-a-block(), (4, 5), 'from a block of a sub';

module B {
    my module In { our sub top { 5 }; our $v = 6 }
    our sub f { In::top() }
    our sub v { $In::v }
}
is B::f(), 5, 'a sub of a `my module` in a module';
is B::v(), 6, 'a variable of it';

class C {
    my class In { our sub top { 7 } }
    method f { In::top() }
}
is C.f, 7, 'a sub of a `my class` in a class';

my class D {
    my module In { our sub top { 8 }; our $v = 9 }
    method f { In::top() }
    method v { $In::v }
}
is D.f, 8, 'a sub of a `my module` in a `my class`';
is D.v, 9, 'a variable of it';
is C.f, 7, 'each class has its own';
