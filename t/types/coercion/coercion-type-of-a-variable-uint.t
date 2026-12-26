use Test;

# `UInt()` names a core type that is no class.

my UInt() $l = "5";
is-deeply $l, 5, 'an initializer is coerced';
$l = "9";
is-deeply $l, 9, '... and an assigned value';

sub f { my UInt() $m = 6.5; $m }
is-deeply f(), 6, 'in a routine';

my UInt(Str) $s = "3";
is-deeply $s, 3, 'with the source type named';

dies-ok { my UInt() $n = -1 }, 'a value out of range is refused';

done-testing;
