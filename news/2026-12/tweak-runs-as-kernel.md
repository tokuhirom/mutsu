# A TWEAK or BUILD that computes attributes runs without a frame

A construction phase step whose body only reads the new object's attributes, calls their generated
accessors, does arithmetic and comparisons, calls `max`/`min` on two numbers and stores
attributes, such as

```raku
submethod TWEAK() {
    $!rank  = 1 + ($!right ?? $!right.rank !! 0);
    $!depth = 1 + max($!left ?? $!left.depth !! 0, $!right ?? $!right.depth !! 0);
}
```

now runs as a method kernel instead of on a method frame (ADR-22710). Its stores are buffered and
committed together at the end, after every value has passed its attribute's type check. If
anything cannot be answered exactly (a user `Bool`, an overridden accessor, a user `max`, a value
the attribute refuses), nothing has been stored yet, and the step runs on its frame as before.
`MUTSU_PHASE_KERNEL=off` turns this off.

Graph's `HeapNode.new(:value, :left, :right)` drops from about 69,000 to 29,000 instructions, and
the Grid-graph application benchmark (40×40) runs 13% fewer instructions. Part of #18267.
