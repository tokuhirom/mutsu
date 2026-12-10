# A BagHash `.pairs` Pair writes its weight through the variable's container

A mutable QuantHash's `.pairs` Pair and `.values` weight cell used to remember
the *name* of the variable that held the `BagHash`/`MixHash`/`SetHash`, and a
weight store (`.value = 3`, `$_ = 0`) wrote the updated QuantHash back into the
environment by that name. A name only resolves where the variable is visible
as that name, so two writes were lost:

```raku
my $c = BagHash.new(<z>);
my $pc = $c.pairs[0];
my &set = { $pc.value = 3 };
set();
say $c;            # was BagHash(z), now BagHash(z(3)) as on rakudo

class C { has $.bh = BagHash.new(<u>); method bump { for $!bh.pairs { .value = 6 } } }
my $o = C.new; $o.bump;
say $o.bh;         # was BagHash(u), now BagHash(u(6))
```

The producer now hands each carrier the variable's own container (boxing the
local slot, the attribute cell or the outer env entry into one), and the store
replaces the QuantHash inside it. The variable reads the same container, so
nothing is written back by name and the call boundary no longer needs to pull
the source name (ADR-19693 stage 5, #19693).

A related, older gap, an element assignment into a List of `.values` cells
(`my @c := $v.values.List; @c[0] = 0`), is tracked as #20890.
