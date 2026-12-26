# An exception in a tap of `Supply.from-list` quits the tap

A `die` in a callback of `Supply.from-list(...).tap` or `Supply.on-demand(...).tap`
left the call of `.tap`. As in Rakudo, it now reaches the `quit` handler of the
tap, and a tap without one says nothing:

```raku
Supply.from-list(1, 2).tap({ .say; die 'x' }, quit => { say "quit: $_" });
say 'after';    # 1, quit: x, after
```

An exception in a tap of a `supply { }` block still leaves `.tap`, as it does in
Rakudo.
