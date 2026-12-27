# Errors in a regex point at what is wrong, and `is export` checks its argument

- `/<[a-z]>/`, `/a{2}/`, `/a % b/`, `/a\b/`, `/(?:a)/` and similar mistakes were
  reported at the start of the regex. The marker now stands where rakudo puts it.
- `/<alpha+digit>/` names the missing `>`, `/a\K/` suggests `<(` and `)>`, and
  `/<~a>/` is a syntax error instead of an internal one.
- `token t { a` without its `}` is "Regex not terminated", not "Confused".
- `class A is export(&foo) { }`, `our $x is export(foo)`, `subset`, `role`,
  `module` and `constant` declarations accepted any argument of `is export`
  silently. All declarations read it alike now: `is export(a => 1)` and
  `is export(:a<x>)` work on a `sub` too, and a value that is no pair is refused.
- `loop (1 2;;) { }` is a "Malformed loop spec", and `repeat { }` without its
  condition and `my \x;` point behind what was read.
