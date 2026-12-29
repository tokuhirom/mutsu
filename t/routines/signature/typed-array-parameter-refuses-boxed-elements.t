use Test;

# `int @x` takes native storage alone; an `array[int]` is a `Positional[Int]`.

plan 15;

sub ints(int @x) { @x.elems }
sub nums(num @x) { @x.elems }
sub strs(str @x) { @x.elems }
sub boxed(Int @x) { @x.elems }

my Int @boxed = 1, 2;
my int @native = 1, 2;
my Num @nums = 1e0, 2e0;
my Str @strs = 'a';
subset Small of Int;
my Small @small = 1, 2;

is ints(@native), 2, 'a native array';
throws-like { ints(@boxed) }, X::TypeCheck::Binding, 'Array[Int]';
throws-like { nums(@nums) }, X::TypeCheck::Binding, 'Array[Num]';
throws-like { strs(@strs) }, X::TypeCheck::Binding, 'Array[Str]';
throws-like { ints(@small) }, X::TypeCheck::Binding, 'an array of a subset';
is boxed(@native), 2, 'a native array for `Int @x`';
is ints(array[int].new(1, 2)), 2, 'array[int].new';

multi pick(int @x) { 'native' }
multi pick(Int @x) { 'boxed' }
is pick(@boxed), 'boxed', 'multi dispatch picks the boxed candidate';
is pick(@native), 'native', '... and the native one';

throws-like { my int @x := Array[Int].new(1, 2) }, X::TypeCheck::Binding, 'a bind';

nok @boxed ~~ Positional[int], 'Array[Int] is no Positional[int]';
ok @native ~~ Positional[Int], 'array[int] is a Positional[Int]';
ok @native ~~ Positional[int], '... and a Positional[int]';
nok Array[Int] ~~ Positional[int], 'nor is the type object';

constant word = int64;
sub words(int64 @x) { @x.elems }
my word @words = 1, 2;
is words(@words), 2, 'a constant that names a native type';
