# with over a value binds a read-only topic

A `with` or `without` whose condition is a value expression now binds a read-only topic, as rakudo binds the value. That covers a routine or method result and an operator expression (#20087):

```raku
sub f { 3 }
with f() { $_ = 4 }          # Cannot assign to an immutable value
class C { has $.a = 1 }
with C.new.a { say .VAR.^name }   # Int
```

Before, mutsu treated the `with` temp (`__with_tmp_N`) like any bare variable topic. So the `given` it desugars to aliased the temp rw: `$_ = 4` was accepted, and `.VAR` answered `Scalar`.

- **At compile time.** The compiler notes the `with` temps whose condition is not a location (`with_value_temps`): not a variable, element, declaration or assignment. Their topic is read-only. A short-circuit operator (`//`, `||`, `&&`, `^^`, `and`, `or`, `?? !!`) hands back the operand it chose, so it counts as a value only when every operand is one. zef's `with $!ver // $!version { ... $_ = ... }` keeps working.
- **At run time.** A call can still return a location, so the `Given` op lets a topic that arrives as a container through rw. That covers an `is rw` accessor's cell, an `is rw` routine's deferred hash entry and a Proxy. `with g() { $_ = 9 }`, `without slot(4) { $_ = 5 }` and `with lv() { $_ = 'a' }` keep writing through.
