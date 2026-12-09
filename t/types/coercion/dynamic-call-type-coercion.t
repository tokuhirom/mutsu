use Test;

plan 10;

# `$x.&(Type)` invokes the type object on `$x`: a coercion, as in rakudo.
# It used to be dispatched as a method named after the type, so
# `.&(Array[Int])` died with "No such method 'Array[Int]'" (OEIS's tests),
# and `.&(Int)` only worked because `.Int` happens to be a method.
my @l = 1, 2, 3;
my $a = @l.&(Array[Int]);
is $a.^name, 'Array[Int]', '.&(Array[Int]) builds a typed array';
is-deeply $a, Array[Int].new(1, 2, 3), 'with the elements';
is (1, 2).&(Int), 2, '.&(Int) on a list coerces to its count';
is "42".&(Int) + 1, 43, '.&(Int) on a Str';
is "3".&(Str).^name, 'Str', '.&(Str)';

# A parameterized type reached through a variable coerces, as its literal
# spelling `Array[Int](...)` does.
my $t = Array[Int];
is $t((4, 5)).^name, 'Array[Int]', 'calling a stored Array[Int]';
my $h = Hash[Int];
is $h((a => 1)).^name, 'Hash[Int]', 'calling a stored Hash[Int]';

dies-ok { <a b>.&(Array[Int]) }, 'element type is still checked';

# A built-in type held in a variable, invoked on a type object, coerces it;
# only the literal `Int(Any)` names a coercion type.
my $ct = Int;
is (quietly $ct(Any)), 0, 'stored Int invoked on Any is Any.Int';
is Int(Any).^name, 'Int(Any)', 'literal Int(Any) is still the coercion type';
