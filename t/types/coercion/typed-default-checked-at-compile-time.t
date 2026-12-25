use Test;

# The value of `is default(...)` is checked against the variable's type while
# the declaration is compiled (#24095).

plan 38;

sub refused(Str $code, Str $got, Str $type) {
    throws-like $code, X::Parameter::Default::TypeCheck, $code,
        message => "Default value '$got' will never bind to a variable of type $type",
        what => 'variable';
}

refused 'my Int $x is default("a")', 'a', 'Int';
refused 'my Int $x is default(4.5)', '4.5', 'Int';
refused 'my Int $x is default(Nil)', 'Nil', 'Int';
refused 'my Int:D $x is default(Int) = 3', '(Int)', 'Int';
refused 'my Int:U $x is default(0)', '0', 'Int';
refused 'my Any $x is default(Mu)', '(Mu)', 'Any';
refused 'my Callable $x is default("x")', 'x', 'Callable';
refused 'our Int $x is default("a")', 'a', 'Int';
refused 'state Int $x is default("a")', 'a', 'Int';
refused 'my Int @x is default(3.5)', '3.5', 'Array[Int]';
refused 'my Int:D @x is default(Int)', '(Int)', 'Array[Int:D]';
refused 'my Int %x is default("a")', 'a', 'Hash[Int]';
refused 'my Int %x{Str} is default("a")', 'a', 'Hash[Int,Str]';
refused 'my (Int $x is default("a"), $y)', 'a', 'Int';
refused 'my constant T = 5; my Str $x is default(T)', '5', 'Str';
refused 'my $t = "a"; my Int $x is default($t)', '(Any)', 'Int';
refused 'my subset E of Int where * %% 2; my E $x is default(3)', '3', 'E';
refused 'my class A { }; my A $x is default(3)', '3', 'A';
refused 'my role R { }; my R $x is default(3)', '3', 'R';
refused '{ my subset E of Int; my E $x is default("a") }', 'a', 'E';
refused 'sub f { my Int $x is default("a"); 1 }; 2', 'a', 'Int';

{
    my @*seen;
    try EVAL '@*seen.push(1); my Int $x is default("a")';
    is-deeply @*seen, [], 'nothing of the program runs before the check';
}

sub gives(Str $code, $expected) { is-deeply EVAL($code), $expected, $code }

gives 'my Int $x is default(3); $x', 3;
gives 'my Int @x is default(3); @x[2]', 3;
gives 'my Int:U $x is default(Int); $x', Int;
gives 'my Int() $x is default("3"); $x', 3;
gives 'my class A { }; my class B is A { }; my A $x is default(B); $x.^name', 'B';
gives '{ my subset E of Int; my E $x is default(4); $x }()', 4;
gives '{ my class C { }; my C $x is default(C.new); $x.defined }()', True;
gives 'my Mu $x is default(Nil) = 4; $x = Nil; $x === Nil', True;
gives 'subset N of Any where Int | Nil; my N %h is default(Nil) = a => 3; %h<b> === Nil', True;
gives 'subset M of Any where Int | Nil; my M $x is default(Nil) = 3; $x = Nil; $x === Nil', True;
refused 'subset O of Any where Int | Str; my O $x is default(Nil)', 'Nil', 'O';
refused 'subset P of Int; my P $x is default(Nil)', 'Nil', 'P';
gives 'my Pair $x is default(a => 1); $x', (a => 1);
gives 'my Positional $x is default([1]); $x[0]', 1;

# A role's attribute default finds the names of the role's body.
gives 'my role R { my &z = { 1 }; has $.x = EVAL q[z()] }; my class A does R { }; A.new.x', 1;
gives 'my role R { my $z = 2; has $.x = EVAL q[$z] }; my class A does R { }; A.new.x', 2;
