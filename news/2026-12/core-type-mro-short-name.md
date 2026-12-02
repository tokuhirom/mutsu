# A core type's `.^mro` no longer scans every class by short name

Resolving the parent chain of a name the class registry does not hold fell
back to a lookup by the name's `::`-tail. That lookup's index is built over
every registered class on first use, about 2.8M instructions. A core type
name such as `Instant` or `Duration` always reached that fallback. Every
benchmark script's `now - $t0` asks for one, through the `.^mro` that
stringifying a `Duration` consults.

The fallback was also the wrong answer for a core type. `Instant` means the
core type, but with a user `grammar My::Instant` declared, `now.^mro` came
back as `(Instant) (Cool) (Any) (Mu) (Grammar) (Match) (Capture)`. A core
type name that the registry does not hold now resolves to no user class.

`string-concat+jit` does 14% fewer instructions per process and
`bench-ctor+jit` 1.6% fewer. #19893.
