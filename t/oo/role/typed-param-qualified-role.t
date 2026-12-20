use Test;

# A package-qualified role name in a signature, a typed variable and a
# smartmatch is checked against the role itself on every call, including
# the calls after the instance type-check memo has the answer.

plan 9;

module Outer::Inner {
    role Shape is export { method area { 0 } }
    class Square does Outer::Inner::Shape {
        has $.side;
        method area { $!side * $!side }
    }
    class Plain { }
}

sub total(Outer::Inner::Shape $s) { $s.area }

my $sum = 0;
$sum += total(Outer::Inner::Square.new(side => $_)) for 1..300;
is $sum, (1..300).map(* ** 2).sum, 'repeated calls bind a qualified role parameter';

my $n = 0;
for ^200 {
    $n++ if Outer::Inner::Square.new(side => 1) ~~ Outer::Inner::Shape;
}
is $n, 200, 'smartmatch against a qualified role name, many times';

nok Outer::Inner::Plain.new ~~ Outer::Inner::Shape, 'a class without the role does not match';

throws-like { total(Outer::Inner::Plain.new) }, X::TypeCheck::Binding,
    'a qualified role parameter refuses a class without the role';

my Outer::Inner::Shape $v = Outer::Inner::Square.new(side => 2);
is $v.area, 4, 'a typed variable takes a qualified role';
throws-like { $v = Outer::Inner::Plain.new }, X::TypeCheck::Assignment,
    'a typed variable with a qualified role refuses another class';

# A type capture binds only a short name, so it never renames a qualified one.
sub cap(::T $x, Outer::Inner::Shape $s) { T.^name ~ ' ' ~ $s.area }
is cap(42, Outer::Inner::Square.new(side => 3)), 'Int 9',
    'a type capture next to a qualified role parameter';
is cap('a', Outer::Inner::Square.new(side => 1)), 'Str 1',
    'the same routine with another captured type';

class Holder { has Outer::Inner::Shape @.shapes }
is Holder.new(shapes => (Outer::Inner::Square.new(side => 5),)).shapes[0].area, 25,
    'a typed array attribute with a qualified role';
