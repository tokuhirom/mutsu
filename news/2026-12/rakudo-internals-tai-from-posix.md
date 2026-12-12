# `Rakudo::Internals.tai-from-posix` and `Instant.from-posix`'s leap second

`Rakudo::Internals.tai-from-posix($posix, $prefer-leap-second)` now answers
the TAI seconds of a POSIX time, in the POSIX time's own numeric type, as on
rakudo. Trait::Traced stamps every trace with it (#21331).
`Instant.from-posix($posix, True)` now honours its second argument. At the
POSIX second right after an inserted leap second, it picks the leap second
itself, one TAI second earlier. Both share one implementation
(`builtins::arith::tai_from_posix`).
