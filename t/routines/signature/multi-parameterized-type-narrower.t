use v6;
use Test;

# https://github.com/tokuhirom/mutsu/issues/23085
# A parameterized type is narrower than its bare name, and than the same role
# with a wider argument, whichever candidate is declared first.

plan 30;

my Int @ints = 1, 2;
my Int %ints = a => 1;
my int @natives = 1, 2;
role R[::T] { }
class RI does R[Int] { }

{
    multi p(Array $a) { 'Array' }
    multi p(Array[Int] $a) { 'Array[Int]' }
    is p(@ints), 'Array[Int]', 'sub: Array[Int] beats an earlier Array';
    is p([1]), 'Array', '... which takes a plain Array';
    is p(Array[Int]), 'Array[Int]', '... and a type object';
    is p(Array), 'Array', '... and the bare type object';
}
{
    multi p(Array[Int] $a) { 'Array[Int]' }
    multi p(Array $a) { 'Array' }
    is p(@ints), 'Array[Int]', 'sub: Array[Int] beats a later Array';
    is p([1]), 'Array', '... which takes a plain Array';
}
{
    multi p(Array:D $a) { 'Array:D' }
    multi p(Array[Int] $a) { 'Array[Int]' }
    is p(@ints), 'Array[Int]', 'sub: Array[Int] beats Array:D';
}
{
    multi p(Hash $a) { 'Hash' }
    multi p(Hash[Int] $a) { 'Hash[Int]' }
    is p(%ints), 'Hash[Int]', 'sub: Hash[Int] beats Hash';
    is p({}), 'Hash', '... which takes a plain Hash';
}
{
    multi p(Positional $a) { 'Positional' }
    multi p(Positional[Int] $a) { 'Positional[Int]' }
    is p(@ints), 'Positional[Int]', 'sub: Positional[Int] beats Positional';
    is p([1]), 'Positional', '... which takes a plain Array';
}
{
    multi p(Positional $a) { 'Positional' }
    multi p(Array[Int] $a) { 'Array[Int]' }
    is p(@ints), 'Array[Int]', 'sub: Array[Int] beats Positional';
}
{
    multi p(@a) { '@a' }
    multi p(Array[Int] $a) { 'Array[Int]' }
    is p(@ints), 'Array[Int]', 'sub: Array[Int] beats @a';
}
{
    multi p(R $a) { 'R' }
    multi p(R[Cool] $a) { 'R[Cool]' }
    multi p(R[Int] $a) { 'R[Int]' }
    is p(RI.new), 'R[Int]', 'sub: R[Int] beats R[Cool] and R';
}
{
    multi p(array $a) { 'array' }
    multi p(array[int] $a) { 'array[int]' }
    is p(@natives), 'array[int]', 'sub: array[int] beats array';
}
{
    multi p($x, Array $a) { 'Array' }
    multi p($x, Array[Int] $a) { 'Array[Int]' }
    is p(1, @ints), 'Array[Int]', 'sub: the second parameter';
}

{
    my class C {
        multi method p(Array $a) { 'Array' }
        multi method p(Array[Int] $a) { 'Array[Int]' }
        multi method p(Any $a) { 'Any' }
    }
    is C.p(@ints), 'Array[Int]', 'method: Array[Int] beats an earlier Array';
    is C.p([1]), 'Array', '... which takes a plain Array';
    is C.p(3), 'Any', '... and Any the rest';
}
{
    my class C {
        multi method p(Array[Int] $a) { 'Array[Int]' }
        multi method p(Array $a) { 'Array' }
    }
    is C.p(@ints), 'Array[Int]', 'method: Array[Int] beats a later Array';
}
{
    my class C {
        multi method p(Array:D $a) { 'Array:D' }
        multi method p(Array[Int] $a) { 'Array[Int]' }
    }
    is C.p(@ints), 'Array[Int]', 'method: Array[Int] beats Array:D';
}
{
    my class C {
        multi method p(Hash $a) { 'Hash' }
        multi method p(Hash[Int] $a) { 'Hash[Int]' }
    }
    is C.p(%ints), 'Hash[Int]', 'method: Hash[Int] beats Hash';
    is C.p({}), 'Hash', '... which takes a plain Hash';
}
{
    my class C {
        multi method p(Positional $a) { 'Positional' }
        multi method p(Positional[Int] $a) { 'Positional[Int]' }
    }
    is C.p(@ints), 'Positional[Int]', 'method: Positional[Int] beats Positional';
    is C.p([1]), 'Positional', '... which takes a plain Array';
}
{
    my class C {
        multi method p(R $a) { 'R' }
        multi method p(R[Int] $a) { 'R[Int]' }
    }
    is C.p(RI.new), 'R[Int]', 'method: R[Int] beats R';
}
{
    my class C {
        multi method p(array $a) { 'array' }
        multi method p(array[int] $a) { 'array[int]' }
    }
    is C.p(@natives), 'array[int]', 'method: array[int] beats array';
}
{
    sub f(Hash[Int] $h) { 'bound' }
    dies-ok { f({ a => 1 }) }, 'a plain Hash is no Hash[Int], whatever its values';
    is f(%ints), 'bound', '... and an Int hash is';
    my Hash[Int] $typed;
    dies-ok { $typed = { a => 1 } }, 'nor is it assignable to a Hash[Int] variable';
}
