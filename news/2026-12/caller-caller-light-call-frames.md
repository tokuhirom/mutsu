# `$CALLER::CALLER::x` counts light calls as frames

A `$CALLER::CALLER::x` (or any `CALLER::` chain two or more frames deep) read
`Nil` when the frames between the reader and its target were entered through
the light positional call path, for example when the middle routine declared a
dynamic of its own:

```raku
sub g { $CALLER::CALLER::x }
sub f1($n) { my $y is dynamic = 1; g() }
sub f2($n) { my $x is dynamic = 91; f1($n) }
say f2(1);   # 91 (was Nil)
```

A light call records its calling frame only when some code in the program
reads caller frames (`CALLER_FRAME_READ_SEEN`). The compile-time scan latched
that flag for a reader of the immediate caller only; a deeper reader latched
the general reflective flag instead, so the light calls skipped their frames
and the depth counted the wrong one. A `CALLER::` read two or more frames deep
now latches the caller-frame flags too (#20517).
