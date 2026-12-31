# `$.x` of a read-only attribute keeps the value it answered

`$.x` calls the accessor. For an attribute without `is rw` that is a value, which
no later operand changes; mutsu read the attribute again after the other operands:

```raku
class P { has $.ro = 2; method inc { $!ro++; $!ro }; method a { $.ro + self.inc } }
say P.new.a;     # 5 (was 6)
```

An `is rw` attribute answers its container, and a method called on it now gets
what the container holds once the arguments ran, for `$.s.substr(self.change)`
and for `$o.s.substr($o.change)` alike.

In `$.a[0].substr(self.change)` the element is found before the arguments run,
so an argument that replaces the array does not change which element is read.
