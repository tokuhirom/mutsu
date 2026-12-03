# given and with over an rw accessor alias the attribute

A `given` or `with` whose topic is an `is rw` accessor call now aliases the attribute's container, as in rakudo (#20067):

```raku
class D { has $.a is rw = 1 }
my $d = D.new;
given $d.a { say .VAR.^name; $_ = 5 }   # Scalar
say $d.a;                               # 5
```

Before, the topic held a copy of the value. `$_ = 5` died with "Cannot assign to an immutable value", and `.VAR` named the value's type.

The topic expression, and a `with`'s once-evaluated temp, now ask the accessor for its container. This is the same marker `.VAR` on a method-call result already uses (`mark_trailing_method_call_as_accessor_ref`). A read-only accessor and any other method ignore it and still answer the value, so `given $d.ro { $_ = 2 }` still dies.
