use Test;

# A name written where a parameter's type goes may stand for a value: an enum
# value or a constant. It is the value's type plus a check against the value.

plan 21;

enum Shape <circle square>;
constant FIVE = 5;

sub one(circle $x) { $x }
is one(circle), circle, 'an enum value accepts itself';
throws-like { one(square) }, X::TypeCheck::Binding::Parameter,
    message => /'Constraint type check failed' .* '$x' .* 'expected Shape::circle but got Shape::square'/,
    'and refuses another value of its enum';
throws-like { one("a" but 1) }, X::TypeCheck::Binding::Parameter,
    message => /'expected Shape'/, 'and a value of another type by that type';

sub named(circle :$x) { $x }
is named(x => circle), circle, 'a named parameter';
dies-ok { named(x => square) }, 'a named parameter refuses another value';

class A { method m(circle $x) { $x } }
is A.m(circle), circle, 'a method parameter';
throws-like { A.m(square) }, X::TypeCheck::Binding::Parameter,
    message => /'expected Shape::circle but got Shape::square'/,
    'a method parameter refuses another value';

is (-> circle $x { "block" })(circle), 'block', 'a pointy block';
throws-like { for circle, square -> circle $x { } }, X::TypeCheck::Binding::Parameter,
    message => /'expected Shape::circle but got Shape::square'/, 'a loop parameter';

sub less(Less $x) { $x }
is less(Less), Less, 'a value of a core enum';

{
    my $refused = 0;
    for ^300 { one(circle); try { one(square); 1 } // $refused++ }
    is $refused, 300, 'the answer for one value is not kept for another';
}

sub five(FIVE $x) { $x }
is five(5), 5, 'a constant accepts its value';
throws-like { five(6) }, X::TypeCheck::Binding::Parameter,
    message => /'Constraint type check failed' .* 'expected 5 but got 6'/,
    'the error of a constant names its value';

# In a multi, the value is narrower than its type.
multi bare(circle) { 'value' }
multi bare(Shape)  { 'type' }
is bare(circle), 'value', 'multi: a bare enum value beats its enum';
is bare(square), 'type',  'multi: the enum takes the other value';

multi variable(Shape $x)  { 'type' }
multi variable(circle $x) { 'value' }
is variable(circle), 'value', 'multi: the same with variables';
is variable(square), 'type',  'multi: the same with variables, the other value';

multi numeric(Int $x)    { 'Int' }
multi numeric(circle $x) { 'value' }
is (numeric(circle), numeric(square), numeric(5)).join(' '), 'value Int Int',
    'multi: an enum value beats Int';

multi each-value(circle $x) { 1 }
multi each-value(square $x) { 2 }
is (each-value(circle), each-value(square)).join, '12', 'multi: one candidate for each value';

class B {
    multi method f(Shape $x)  { 'type' }
    multi method f(circle $x) { 'value' }
}
is B.f(circle), 'value', 'multi method: the value';
is B.f(square), 'type',  'multi method: the type';
