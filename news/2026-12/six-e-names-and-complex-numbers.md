# 6.e pseudo-packages and Complex answers follow Rakudo (#23501)

Under `use v6.e.PREVIEW`:

- `log`, `log2`, `log10` and `sqrt` of a negative number, and `atanh` outside
  -1 .. 1, answer a `Complex` instead of `NaN`.
- A `Range` is true when it has an element, so `(1 .. 0).Bool` is `False`.
- `$MY::x`, `&MY::x` and `MY::A` see only the names of their own block; a name
  of an outer block is an `X::NoSuchSymbol` Failure.
- `DYNAMIC::<$x>` finds an `is dynamic` variable of the caller on every call,
  where the second call used to miss it.
- A program run by `EVAL` is of the language version of the program running it.
