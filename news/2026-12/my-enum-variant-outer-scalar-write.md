# A block's `my enum` no longer drops writes to a same-named scalar

`my $o; { my enum G <x o>; $o = 5 }; say $o` printed `(Any)`: the block
recorded the enum value names as its lexicals under their bare names, which
is also the env key of a scalar (`$o` is stored as `o`), so block exit tore
the outer `$o` down. The values are now recorded under the enum keys they
are actually bound to, and the write survives. (#20757)
