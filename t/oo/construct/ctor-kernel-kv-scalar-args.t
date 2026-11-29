use Test;

# `Class.new(k => v, ...)` with literal named values takes the construction
# kernel's Pair-free lane, which matches the call's keys by symbol and stores
# a built-in scalar (Int, Num, Str, Bool, Rat, FatRat, Complex) without the
# general per-value checks. Each case runs a few times so the kernel for its
# key set is built and then reused, and argument order varies per call.

plan 15;

class Animal { has $.name; has $.legs }
class Dog is Animal { has $.breed }

my @dogs;
for ^4 {
    @dogs.push: Dog.new(name => "Rex", legs => 4, breed => "Lab");
    @dogs.push: Dog.new(breed => "Pug", name => "Max", legs => 3);
    @dogs.push: Dog.new(legs => 2, breed => "Mix", name => "Bo");
}
is @dogs.map({ "{.name}/{.legs}/{.breed}" }).unique.join(','),
    'Rex/4/Lab,Max/3/Pug,Bo/2/Mix', 'keys in any order land in their own attributes';

class S { has $.v; method raw { $!v } }
my @vals = 42, 2.5e0, "str", True, 1/3, FatRat.new(1, 7), 1+2i;
for ^3 {
    for @vals -> $want {
        my $got = S.new(v => $want).v;
        if $_ == 2 {
            is-deeply $got, $want, "a {$want.^name} value is stored as it is";
        }
    }
}

for ^3 { S.new(v => 1) }
is S.new(v => [1, 2]).raw.raku, '$[1, 2]', 'an Array in a $ attribute is still itemized';
is S.new(v => Nil).v, Any, 'Nil still resets to the default';

class T { has Int $.n; has Str:D $.s = "d"; has Int:U $.u }
for ^3 { T.new(n => 1, s => "a") }
is T.new(n => 7, s => "x").n, 7, 'a typed attribute takes a matching value';
for ^3 {
    throws-like { T.new(n => "nope") }, X::TypeCheck::Assignment,
        'a typed attribute refuses a mismatching built-in scalar' if $_ == 2;
}
for ^3 {
    dies-ok { T.new(u => 3) }, 'a defined value for a :U attribute dies' if $_ == 2;
}
is T.new(n => 3).s, 'd', 'the kernel still serves the class after refusals';

class U { has $.a; has $.b }
for ^3 { U.new(a => 1, zzz => 2) }
my $u = U.new(a => 5, zzz => 9);
is-deeply ($u.a, $u.b), (5, Any), 'a key that is no attribute is dropped';
