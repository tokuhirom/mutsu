use Test;

# One call site sees arguments of many kinds in turn. Each kind has its own
# dispatch key, so no answer remembered for one may serve another (#23856).

plan 44;

class Node { }
class Leaf is Node { }
role Mark { }
class Other { }
my class Hidden { }

multi kind(Int:U)  { 'Int:U' }
multi kind(Int:D)  { 'Int:D' }
multi kind(Str:D)  { 'Str' }
multi kind(Num:D)  { 'Num' }
multi kind(Bool:D) { 'Bool' }
multi kind(Mark:D) { 'Mark' }
multi kind(Leaf:D) { 'Leaf' }
multi kind(Leaf:U) { 'Leaf:U' }
multi kind(Node:D) { 'Node' }
multi kind(Hidden) { 'Hidden' }
multi kind(Array:D) { 'Array' }
multi kind(List:D) { 'List' }
multi kind(Hash:D) { 'Hash' }
multi kind(Array[Int]) { 'Array[Int]' }

my Int @typed = 1, 2;
my @plain = 1, 2;

for ^2 {
    my @got = (
        1, Int, 'a', 1e0, True, Leaf.new, Leaf, Node.new, Hidden, Hidden.new,
        @plain, (1, 2), {a => 1}, @typed, Other.new but Mark,
    ).map(-> $v { kind($v) });
    is @got.join(' '),
        'Int:D Int:U Str Num Bool Leaf Leaf:U Node Hidden Hidden Array List Hash Array[Int] Mark',
        "round $_: each kind reaches its own candidate";
    is kind(@plain), 'Array', "round $_: an array variable";
    is kind(@typed), 'Array[Int]', "round $_: a typed array variable";
}

# The same with the value in a named argument.
multi named(Int:D :$v!) { 'Int' }
multi named(Str:D :$v!) { 'Str' }
multi named(Leaf:D :$v!) { 'Leaf' }
multi named(Leaf:U :$v!) { 'Leaf:U' }
multi named(:@v!) { 'positional' }
multi named(Int:D :$w!) { 'w' }

for ^2 {
    for (1, 'Int'), ('a', 'Str'), (Leaf.new, 'Leaf'), (Leaf, 'Leaf:U'), ([1, 2], 'positional') -> ($v, $want) {
        is named(:$v), $want, "round $_: :v of $want";
    }
    is named(:w(1)), 'w', "round $_: another name";
}

# A native variable and a boxed value at one call.
multi width(int $) { 'native' }
multi width(Int $) { 'boxed' }
my int $n = 1;
my Int $b = 1;
for ^2 {
    is width($n), 'native', "round $_: a native variable";
    is width($b), 'boxed', "round $_: a boxed variable";
}

# Constructor arguments: a typed container is not an untyped one.
class Holder { has Int @.items; has $.tag }
is Holder.new(items => @typed, tag => 1).items.join(','), '1,2', 'a typed array for a typed attribute';
is Holder.new(items => @plain, tag => 'x').items.join(','), '1,2', 'an untyped array of Ints';
dies-ok { Holder.new(items => ['a'], tag => 1) }, 'an untyped array of Strs is refused';
is Holder.new(tag => Leaf).tag.^name, 'Leaf', 'a type object argument';
is Holder.new(tag => Leaf.new).tag.defined, True, 'an instance of the same class';

my $outer = Node.new;
# Type names that an outer or core type also has.
{
    my class Node { method who { 'inner' } }
    sub take(Node $x) { $x.who }
    is take(Node.new), 'inner', 'a lexical type hides the outer one in a signature';
    dies-ok { take($outer) }, 'the outer type is refused there';
}
sub outer-node(Node $x) { $x.^name }
is outer-node(Leaf.new), 'Leaf', 'the outer type is meant again outside';
{
    my class Forest {
        my class Frog { method croak { 'croak' } }
        method f { my Frog $x = Frog.new; $x.croak }
        method g(Frog $x) { $x.croak }
        method frog { Frog.new }
    }
    is Forest.new.f, 'croak', 'a type of a lexical class, named in a method';
    is Forest.new.g(Forest.new.frog), 'croak', 'and in a signature';
}
sub same(::T $a, T $b) { T.^name }
is same(1, 2), 'Int', 'a type capture';
is same('a', 'b'), 'Str', 'the capture bound to another type';
dies-ok { same(1, 'b') }, 'the capture is checked';
module Shapes { class Item { }; our sub take(Item $x) { $x.^name } }
is Shapes::take(Shapes::Item.new), 'Shapes::Item', 'a package type by its short name';
dies-ok { Shapes::take(Node.new) }, 'another type is refused there';

# A type of a class that has a core role's name.
{
    class Shelf {
        class Iterable { method where-from { 'shelf' } }
        method take(Iterable $x) { $x.where-from }
        method make { Iterable.new }
    }
    is Shelf.new.take(Shelf.new.make), 'shelf', 'a nested class hides a core role';
    dies-ok { Shelf.new.take([1, 2]) }, 'the core role is refused there';
}
sub core-role(Iterable $x) { $x.elems }
is core-role([1, 2]), 2, 'the core role is meant again outside';

# Typed and plain hashes, and variables a closure captured.
multi hashed(Hash[Int] $) { 'Hash[Int]' }
multi hashed(Map $)       { 'Map' }
multi hashed(Any $)       { 'Any' }
my %plain = a => 1;
my Int %ints = a => 1;
for ^2 {
    my @got = (%ints, %plain, Map.new((a => 1)), 1).map(-> $v { hashed($v) });
    is @got.join(' '), 'Hash[Int] Map Map Any', "round $_: kinds of hashes";
}
for ^2 {
    my $held = 1;
    my &swap = { $held = $held ~~ Int ?? 'a' !! 1 };
    my @got = do for ^4 { my $k = kind($held); swap(); $k };
    is @got.join(' '), 'Int:D Str Int:D Str', "round $_: a captured variable keys by its contents";
}
