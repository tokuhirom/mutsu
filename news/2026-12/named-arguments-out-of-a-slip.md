# `f(|%h)` no longer fills a positional parameter

A routine with only positional parameters bound the elements of a slipped hash
to them: `sub f($x) { $x }; f(|%h)` returned a `Pair`. The elements are named
arguments, so the call now dies as it does on Rakudo. A named argument with an
empty name (`f(|%("" => 1))`) is refused too, unless a slurpy hash or an
anonymous `:$` takes it.

Also fixed, all found by RakuLaws (#23527):

- `while (my $n++) < 3 { … }` never ended, because the declaration made a new
  variable on every pass.
- `$endless[^0]` never ended, and `$seq.head(0)` pulled one element.
- `my @a = 1 ... 4 ... 1` gave `[1]`, and a list between two `...` operators
  was misread.
- `bag().roll(*)` was an endless list, `MixHash.new("a").Mix` stayed a
  `MixHash`, `@a.splice(<2>, *-1)` counted from 0, and `for $range.list { $_ = 1 }`
  was accepted.
