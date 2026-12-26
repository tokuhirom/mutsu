# A hot routine checks each value against `UInt`

A routine called often runs a specialized body, and that body remembered the
answer of a type check per kind of value ("an `Int` passes"). `UInt`, the sized
native types and subsets look at the value itself, so after some hundred good
calls a bad value went through:

```raku
subset Small of Int where * < 100;
sub f($k)     { my $x = $k; $x ~~ Small }
sub g(Int $k) { my UInt $x = $k; $x }
sub h(Int $k) { my int8 $x = $k; $x }
for ^600 { f(3); g(3); h(3) }
say f(700);   # said True, now False
say g(-7);    # said -7, now dies
say h(300);   # said 300, now 44
```

`num32` was not rounded either. Declarations of such a type are now left to
the ordinary path, and `~~` remembers an answer only when the kind decides it.
