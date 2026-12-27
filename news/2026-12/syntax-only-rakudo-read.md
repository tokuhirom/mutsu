# Syntax that only rakudo read

A check of `mutsu-syntax` over a corpus of modules found 28 forms that mutsu
refused, hung on or crashed at, and rakudo reads (or refuses with a message):

- A keyword is a label in front of `: ` (`default: say 1`), and a routine's name
  in a term (`my $x = default;`). Where a `use` names a module the parser cannot
  find, a name nothing declares may be one of its exports (`my T ($a, $b)`,
  `%h{POST}`).
- `(repeat -> $x { … } while 0)`, `take-rw if $cond`, `color .5, .01` and
  `grammar G is repr('P6opaque') { }`.
- `use v6.e.*`, `use v6.d.2+`. A version with a `+` now takes the newest
  language revision, as in rakudo.
- `"$.θ"` and `qq|$.é()|`; in `"$.a-"` the dash is text.
- `S[\d] += 3` and `ss[a] ~= "x"`.
- `sub f(Array ($y, $z) = [1, 2])`. The default of a parameter that is only a
  sub-signature is now bound; `sub f(($y) = [1])` gave `Nil` before.
- An unspace at the end of a closure in a string (`"{ 1 \ }"`), and heredocs that
  a closure of a substitution or a regex starts (`s/a/{q:to/E/}/`).
- `my &infix:<> = { … }` and its `prefix` and `postfix` forms, which are
  variables and no operators.
- `5 [[]] 3` and `sub f() is DEPRECATED(') { }` are compile errors, no crash.
