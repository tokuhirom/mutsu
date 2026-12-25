use Test;

# The `multi`s a role body declares are one family of that role's, whichever
# type composes it (#24148).

plan 18;

{
    role R1 { multi sub f(Int $x) { "R $x" }; method m { f(3) } }
    role V1 { multi sub f(Int $x) { "V $x" }; method m { f(3) } }
    class A1 does R1 { }
    class B1 does V1 { }
    is A1.new.m, 'R 3', "a role's multi, not another role's";
    is B1.new.m, 'V 3', '... and the other way round';
    is (1 but R1).m, 'R 3', '... in a mixin';
    is (1 but V1).m, 'V 3', '... in a mixin of the other role';
    is V1.m, 'V 3', '... in a pun';
}

{
    role R2 { proto sub f(|) {*}; multi sub f(Int $x) { "R $x" }; method m { my $n = 3; f($n) } }
    role V2 { proto sub f(|) {*}; multi sub f(Int $x) { "V $x" }; method m { my $n = 3; f($n) } }
    class A2 does R2 { }
    class B2 does V2 { }
    is A2.new.m, 'R 3', 'with a proto in both roles';
    is B2.new.m, 'V 3', '... the other role';
}

{
    role R3 { multi sub f(Int $x) { "R $x" }; method m { f(3) } }
    role V3 { multi sub f(Int $x) { "V $x" }; method n { f(3) } }
    class A3 does R3 does V3 { }
    is A3.new.m, 'R 3', 'two roles of one class';
    is A3.new.n, 'V 3', '... the other role';
}

{
    role R4 { multi sub f(Int $x) { "R $x" }; method m { f(3) } }
    class A4 does R4 { multi sub f(Int $x) { "A $x" }; method n { f(3) } }
    is A4.new.m, 'R 3', "the class's own multi is no candidate of the role's";
    is A4.new.n, 'A 3', "... nor the role's of the class's";
}

{
    role P5 { multi sub f(Int $x) { "P $x" }; method m { f(3) } }
    role R5 does P5 { multi sub f(Int $x) { "R $x" }; method n { f(3) } }
    class A5 does R5 { }
    is A5.m, 'P 3', 'a role that does another role: the inner role';
    is A5.n, 'R 3', '... the outer role';
    is (1 but R5).m, 'P 3', '... the inner role in a mixin';
}

{
    role P6 { sub f(Int $x) { "P $x" }; method m { f(3) } }
    role R6 does P6 { sub f(Int $x) { "R $x" }; method n { f(3) } }
    class A6 does R6 { }
    is A6.m, 'P 3', 'the same with a plain sub';
    is (1 but R6).m, 'P 3', '... in a mixin';
}

{
    role R7 { my $c = 10; multi sub f(Int $x) { ++$c }; method m { &f(3) } }
    role V7 { my $c = 20; multi sub f(Int $x) { ++$c }; method m { (1, 2).map({ f($_) }).join(' ') } }
    class A7 does R7 { }
    class B7 does V7 { }
    is A7.m ~ '|' ~ B7.m, '11|21 22', 'the multis write the variables of their own body';
}

is EVAL(q[{ role R8 { multi sub f(Int $x) { "R $x" }; method m { f(3) } }; class A8 does R8 { }; A8.m ~ (1 but R8).m }]),
    'R 3R 3', 'a role in a block of an EVAL';
