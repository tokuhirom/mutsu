# Native conversions, INIT values, labels and other rows of rakudo's own tests

These differences came up when running the test files of the rakudo repository
(#24992).

- A native variable, a computation on native variables, or the call of a routine
  with a native return type converts to the native type it is stored into:
  `my int $i = 3; my num $n = $i` is `3e0`.
- A routine declared `--> int`, `--> num` or `--> str` refuses an answer of
  another type; it used to pass any value on.
- `7 => $i` with a native `$i` holds the value, not the variable.
- `INIT $x` and `CHECK $x` answer the variable itself, so `my $y = INIT $x` has
  the value `$x` has at that place.
- `<`, `>`, `<=`, `>=` and `<=>` answer a `Failure` for a `Complex` with an
  imaginary part instead of dying at once.
- A label may stand before any statement and is a term from there on:
  `FOO: my $x = 1; say FOO.line`.
- `[andthen]`, `[notandthen]` and `[orelse]` set `$_` to the element before, and
  call a block with it: `[andthen] 42, $_ + 1` is `43`.
- The text of an enum member whose value is an allomorph is that of the value.
- `has $.v is default(T)` in a role with the type parameter `T` restores the
  argument, not `T`, when `Nil` is assigned.
