# A routine's wrap chain lives on the routine

`.wrap` now stores its wrapper in the wrapped routine's own `RoutineCell`
(ADR-20889 W1, #20889). Before, it went into a program-wide table keyed by the
routine's name. A call finds the chain on the routine it reaches. It no longer
guesses from the name whether the wrapped routine is the callee.

Each entry of a scope makes a new clone of a routine declared there, as in
rakudo. A wrap made at run time stays on the clone it was made on. Two
same-named routines of different scopes no longer share a chain:

```raku
sub plain-wp { sub wp { 'x' }; wp() }
sub wrapped-wp { sub wp { 'y' }; &wp.wrap(-> |c { 'W' ~ callsame() }); wp() }
say plain-wp(), wrapped-wp(), plain-wp();   # xWyx (was xWyWy)

sub outer($n) {
    sub inner { "i$n" }
    &inner.wrap(-> |c { '<' ~ callsame() ~ '>' }) if $n == 1;
    inner()
}
say outer(1), outer(2);                     # <i1>i2 (was <i1><i1>)
```

Other changes that come with the move:

- A `.clone` of a routine keeps the wrappers it had when it was cloned.
- `WrapHandle.restore` works through the routine the handle keeps, even after
  the routine's scope has ended.
- The name-keyed tables are gone: `name_to_sub`, `sub_names`, `sub_packages`,
  `callable_ids` and the chains by sub id. So are the heuristics
  `routine_wrap_key` and `wrapped_sub_is_the_callee`.

Two kinds of routine still have no registration cell of their own: a native
routine wrapped through its forwarding `Sub`, and a multi family's dispatcher.
Both keep one cell per name. Moving a multi family's chain onto its proto is
left for a later slice.
