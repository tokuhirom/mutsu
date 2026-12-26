# A wrapped routine is a `Sub+{Routine::Wrapped}`

- `.^name`, `.WHAT`, `.^mro` and `.raku` of a routine or regex that was `.wrap`ped show the role `Routine::Wrapped`, as in Rakudo. The role stays after `.unwrap`.
- A role mixed into a sub with a return type joins the type that has it: `sub f(--> Int) { }; &f does R` is a `Sub+{Callable[Int]}+{R}`.
- `.assuming` of a wrapped routine hands its wrapper all arguments. It died with "Too few positionals passed".
- `.subst-mutate` takes `:ov` and `:ex`, and `.subst` takes `:overlap` and `:exhaustive`.
- `/ @(&g) /` with a wrapped regex `&g` matches again, and calls the wrapper only where the regex can start. In a list such as `@(&g, "abc")` a named regex competes for the longest match.
- `.^mro` lists each role application of a `but` or `does` as a level of its own, as Rakudo does.
- A match against `/ <g> | q /` with a wrapped regex `<g>` no longer dies where no branch can start.
- A regex with a role mixed in is false, as in Rakudo, and stringifies with the warning of its type (`Regex+{R} object coerced to string`).
- `.so` and `.not` ask the `Bool` method of a role mixed into a built-in value: `(3 but role { method Bool { False } }).so` is `False`.
