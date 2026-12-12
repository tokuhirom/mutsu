# A method's wrap chain lives on the method

ADR-21055 M1, slice 1. A user method's `.wrap` chain now lives on its
declaration's `RoutineCell`, as a sub's does since ADR-20889 W1, instead of
being found by its `(class, method, candidate)` key alone. Two rakudo
behaviours follow from that:

```raku
class P { method m { "p" } }
P.^lookup('m').wrap(-> |c { "W(" ~ callsame() ~ ")" });
my $meth = P.^lookup('m');
say $meth(P);                  # W(p)      (was: p)
my $c = P.^lookup('m').clone;
$c.wrap(-> |c { "C(" ~ callsame() ~ ")" });
say P.m, $c(P);                # W(p)C(W(p)) (was: C(W(p))p)
```

A direct call of a `Method` object runs its wraps, and a `.clone` of a method
object is a method of its own: it starts from the original's chain and its
later wraps stay on it.

The class or role whose method table holds a declaration claims its cell. A
role's method composed into a class gets a fork, so wrapping one composing
class's method leaves the others alone, and the wraps a role method's traits
made at declaration carry into every class that composes it. A method object a
metaclass's `add_method` re-adds keeps its cell, so a wrap made on it first
stays.

`docs/rakudo-divergences.md` C21 records the D1 decision: a multi candidate's
wrap is seen even after its wrapped dispatcher has run, where rakudo's dispatch
cache hides it.
