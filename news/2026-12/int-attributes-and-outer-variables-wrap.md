# Expressions on `int` attributes and outer variables wrap

```raku
class C { has int $!v = 9223372036854775807; method m { $!v + 1 } }
say C.new.m;                     # -9223372036854775808, was 9223372036854775808

my int $v = 9223372036854775807;
sub f { $v + 1 }
say f;                           # -9223372036854775808, was 9223372036854775808
```

Rakudo picks the machine operation for these as it does for a `my int` of the
same block. So does mutsu now: in methods, in routines around which the variable
is declared, and in the defaults of parameters and attributes. `$!v += 5` died
with "Cannot unbox 64 bit wide bigint" before.

`$v += $big` in a sub, where `$big` is an `Int` and the sum does not fit, is
refused. It wrapped before.
