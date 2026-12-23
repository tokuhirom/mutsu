use v6;
use Test;

# `Array[Int]` and `Array[Cool]` are two classes, neither of which is the
# other; only the arguments of a role are covariant (#23098).

plan 37;

nok Array[Int] ~~ Array[Cool], 'Array[Int] is not an Array[Cool]';
nok Array[Int] ~~ Array[Any], '... nor an Array[Any]';
nok Array[Int] ~~ Array[Mu], '... nor an Array[Mu]';
nok Array[Array[Int]] ~~ Array[Array], '... nested arguments included';
nok Array[Any] ~~ Array[Mu], 'Any and Mu are different arguments';
nok Array[Int:D] ~~ Array[Int], 'a smiley makes a different argument';
nok Array[Int] ~~ Array[Int:D], '... in both directions';
ok Array[Int:_] ~~ Array[Int], "... unless it is the :_ one";
ok Array[Int] ~~ Array[Int], 'the same argument is the same class';
ok Array[Int] ~~ Array, 'Array[Int] is an Array';
nok array[int] ~~ array[int32], 'native arrays too';
nok Hash[Int] ~~ Hash[Cool], 'Hash[Int] is not a Hash[Cool]';
nok Hash[Int, Str] ~~ Hash[Int], 'a key type makes a different class';
nok Hash[Int, Str] ~~ Hash[Cool, Str], '... and so does the value type';

ok Positional[Int] ~~ Positional[Cool], 'a role is covariant';
ok Array[Int] ~~ Positional[Cool], 'and so is a class that does it';
ok Hash[Int] ~~ Associative[Cool], '... or a Hash';

subset Even of Int where * %% 2;
nok Array[Even] ~~ Array[Int], 'a subset is not its base as a class argument';
ok Positional[Even] ~~ Positional[Int], 'but conforms to it as a role argument';

my Int @ints = 1, 2;
nok @ints ~~ Array[Cool], 'a typed array is not an Array of a wider type';
ok @ints ~~ Array[Int], '... but one of its own';
ok @ints ~~ Positional[Cool], '... and a Positional of the wider one';

class Animal { }
class Dog is Animal { }
my Dog @dogs;
nok @dogs ~~ Array[Animal], 'user classes: the class is invariant';
ok @dogs ~~ Positional[Animal], 'user classes: the role is covariant';

my @plain;
nok @plain ~~ Array[Any], 'an untyped array is no Array[Any]';
nok @plain ~~ Array[Mu], '... nor an Array[Mu]';

constant Alias = Int;
my Alias @aliased;
ok @aliased ~~ Array[Int], 'a constant names the type it holds';
ok @ints ~~ Array[Alias], '... on either side';

my Int %untyped-keys;
my Int %str-keys{Str};
sub by-key(Hash[Int, Str] $h) { 'ok' }
sub by-value(Hash[Int] $h) { 'ok' }
is by-key(%str-keys), 'ok', 'Hash[Int, Str] takes a hash with that key type';
is by-value(%untyped-keys), 'ok', 'Hash[Int] takes a hash without one';
throws-like { my &f = &by-key; f(%untyped-keys) }, X::TypeCheck::Binding,
    'Hash[Int, Str] refuses a hash without a key type';
throws-like { my &f = &by-value; f(%str-keys) }, X::TypeCheck::Binding,
    'Hash[Int] refuses a hash with one';
sub wide(Array[Cool] $a) { 'ok' }
throws-like { my &f = &wide; f(@ints) }, X::TypeCheck::Binding,
    'Array[Cool] refuses an Array[Int]';
throws-like { my Array[Cool] $x = @ints }, X::TypeCheck::Assignment,
    '... in an assignment too';
sub elems-of(Cool @a) { @a.elems }
is elems-of(@ints), 2, 'Cool @a takes a my Int @';

nok Positional[Int] ~~ Positional[Int:D], 'a role argument without a smiley is no definite one';
nok Positional[Int:D] ~~ Positional[Cool:D], '... and a definite one conforms to its own type only';
