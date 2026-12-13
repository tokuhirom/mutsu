# A role body runs after the composing class's attribute traits

A class declaration composes its header roles before its body. Until now a
composed role's body ran right then, before the class body's custom attribute
traits. To let a body that names `$?CLASS` still see those traits' effects,
mutsu ran the traits once on stand-in attributes and again for real, so a trait
with a side effect ran twice (#21526):

```raku
multi sub trait_mod:<is>(Attribute $a, :$ord!) { note "trait $ord" }
role R { note "body for {$?CLASS.^name}" }
class C does R { has $.x is ord(1) }
# was: trait 1 / body for C / trait 1    now (as rakudo): trait 1 / body for C
```

Rakudo specializes a role at the class's closing brace. A class declaration
now holds its roles' bodies back until its body has run, and the stand-in trait
pass is gone. While a body runs, the role's own methods are hidden from the
class, as they are in rakudo, so `::?CLASS.^find_method` still finds a parent's
method. The bodies of several roles named by one declaration run last-named
first, which is rakudo's order too.
