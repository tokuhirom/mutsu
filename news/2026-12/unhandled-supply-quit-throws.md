# A supply that quits under a tap without a `quit` handler throws

`$supply.tap({ ... })` with no `quit` callback used to ignore a quit. Rakudo's
default handler throws the reason, and mutsu now does the same:

```raku
my $s = Supplier.new;
$s.Supply.map({ die "x" }).tap({ .say });
$s.emit(1);        # dies with "x"
```

The exception leaves the call that caused the quit: `Supplier.quit`, the
`emit` whose stage died, or the `tap` of an on-demand supply that dies while
it starts. The taps registered after the one that throws are not told, and a
`supply` block is closed before the exception leaves. A `react`, a `whenever`,
`.Promise`, `.Channel` and `.share` hear the quit themselves, as before.

An exception from the callable of a `map`, `grep`, `unique`, `reduce`,
`produce` or `sort` stage now belongs to that stage. A `CATCH` around the
`emit` used to run for it even when a `quit` handler took it, and `unique`,
`squish`, `reduce` and `sort` threw it out of `emit` or `done` instead of
quitting.
