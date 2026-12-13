# `Supply.Promise` over a nested supply source keeps the outer supply's emits

`await $supply` (or `$supply.Promise`) on a supply whose `whenever` is driven
over a nested `supply { }` source lost the body's emits. A direct `emit` in the
body was dropped, so the promise was kept with `Nil`. An `emit` in a sub the
body called went back to the nested source's consumer, so the body ran again on
its own output until the stack overflowed.

```raku
my $s = supply {
    sub forward($x) { emit $x }
    whenever supply { emit "a" } -> $l { forward("got $l") }
};
say await $s;   # got a   (was: Too deep recursion)
```

The nested source streams each value into the consuming `whenever` body
synchronously. That path now runs the body like every other `whenever`
dispatch, with the block's own emitter as the innermost active one. When the
promise resolves synchronously, it takes the last value the block's emitter
recorded.

TAP::Harness's `TAP::Async` hit this through its `parser` sub (#21752).
