# `sprintf` names what it refuses, and other small differences

The error of an argument that a directive cannot format shows the arguments and
the format, as in Rakudo: `Directive %d not applicable for value of type Str
(("a",).IterationBuffer) in format '%d'`. `%u` refuses a negative number, which
it used to write as `0`, and `%5%` pads a percent sign.

`"a".chrs` fails instead of answering a NUL character, an assignment to a
`substr-rw` outside the string says which positions there are, `7 mod 0` says
`using div`, `DateTime.new(2024, 1, 1, :hour(5))` lists the candidates, a pair
that is the key of a hash is shown in parentheses, and `.raku` escapes a
combining mark that follows a format character (#24077).

An unhandled `Failure` throws where prefix `+`, prefix `^`, `max` and `min` read
it: `+f()` of a sub that failed answered `0`. `substr-rw` works on an element or
an `is rw` attribute outside an assignment too (`my $r := %h<a>.substr-rw(0, 1)`).
