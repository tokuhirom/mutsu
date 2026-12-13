# `Proxy.new` and its bind skip two pieces of dead work

AttrX::Mooish builds a `Proxy` per lazy attribute access (#15688). Two costs
on that path did nothing:

- A method call on a type object or instance of a built-in class (`Proxy.new`,
  `Int.new`, `Pair.new`) built the plain-method lane's key: one type key per
  argument, about 1.7k instructions each for a named argument. The lane memo
  only ever holds keys for user-declared classes and published mixins, so the
  key could never hit. The key is now skipped up front for any other receiver.
- Binding a Proxy (`my $p := Proxy.new(...)`) unboxed it and boxed it again
  even when its STORE does not close over the variable, which is the only case
  the bind has to change. That case now binds the Proxy as it is.

On a loop of `my $p := Proxy.new(FETCH => $f, STORE => $s)` (callgrind slope
over 200→1000 iterations, JIT and GC off, profiling build) an iteration went
from 31,545 to 27,521 instructions. Pinned by
`t/routines/closure/proxy-bind-keeps-closures.t`.
