use Test;

# A named parameter whose default is an earlier positional parameter
# (`Int :$target = $n`, Math::Sequences' `strict-partitions`) binds that
# value when the call omits it, on every call path (#19680).

plan 9;

sub f(Int:D $n, Int :$target = $n) { "$n/$target" }
is f(3), '3/3', 'an omitted named takes the positional value';
is f(3, :target(5)), '3/5', 'a passed named wins';
is (f(4) for ^2).join(','), '4/4,4/4', 'repeated calls';

sub g($a, :$b = $a) { $b.raku }
is g([1, 2]), '$[1, 2]', 'an untyped default keeps the value';
is g(Any), 'Any', 'a type object';

sub k($a, :$b = $a) { $b = 9; $a }
dies-ok { k(1) }, 'the defaulted named parameter is read-only';

sub m($a is copy, :$b = $a) { $a = 5; $b }
is m(1), 1, 'the default is the value at bind time';

sub r(Int:D $n, Int :$target = $n) {
    return [$n] if $n == 0;
    $target <= 0 ?? [] !! r($n - 1, :target($target - 1))
}
is-deeply r(3), [0], 'a recursive call that passes the named';

sub s(Int:D $n, :$t = $n) { $t + 1 }
is s(41), 42, 'an untyped named over a typed positional';
