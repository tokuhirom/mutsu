# `for @a` keeps its elements when the body assigns `@a`

A `for @a` loop whose body (or a routine it calls) assigned `@a` wholesale,
`@a = 7, 8, 9`, went on to iterate and alias the new contents. Rakudo's Array
iterator holds the storage it started with, so the remaining iterations still
bind the old elements, and a write through the topic reaches containers that
nothing else holds:

```raku
my @b = 1, 2, 3, 4;
for @b { if $_ == 1 { @b = 7, 8, 9, 6 }; $_ += 100 }
say @b;    # [7 8 9 6]  (was [7 108 109 106])
```

mutsu refills the array's node in place, which keeps the container's identity.
Now a live array loop registers its source node for its extent, and the refill
moves the old contents into a fresh node that it hands to the loops iterating
that node. The loop then reads and aliases that node. An ordinary `for @a`
pays one thread-local push per loop and one counter read per iteration, and an
assignment with no loop running pays one empty-list check (#22125).
