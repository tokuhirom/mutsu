# Multi methods pick their native candidate for native arguments

With `multi method m(int $x)` beside `multi method m(Int $x)`, a call that
passes a native value (`my int $i`, an element of a native array, a `has int`
attribute, `$i + 1`) now runs the native candidate, as Rakudo's does and as a
`multi sub` already did. Before, the boxed one always won. A native value of
another kind (`my num` for an `int` parameter) fits no candidate (#23866).
