# A subclass's BUILD sees its parents' attribute defaults

Construction now follows rakudo's `BUILDALL` order. The MRO is walked
least-derived first, and at each class mutsu runs that class's `BUILD` and
then applies the defaults of that class's own attributes (role attributes
composed into it included) that are still unset. Before this change every
deferred default was applied only after the whole BUILD phase, so a
subclass's `BUILD` read a parent attribute as its type object:

```raku
class P { has $.a = 5 }
class C is P { submethod BUILD() { say self.a } }
C.new;   # 5 (was: (Any))
```

This applies to `.new`, to a custom `new` that calls `self.bless`, and to
the native default constructor. Avro's schemas read
`self.aliases() ~~ ()` from a role attribute default inside a subclass
`BUILD`, so their JSON no longer carries `aliases => (Positional)` (#21955).
