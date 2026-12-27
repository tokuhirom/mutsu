# Errors of unfinished code read as in rakudo

More compile errors have rakudo's message and point at rakudo's place:

- a regex, a substitution or a transliteration that never ends (`/abc`,
  `m{abc`, `s/abc`), and what is left open in one (`/<a/`, `/ab'c/`);
- a keyword glued to what follows (`do.foo`, `BEGIN{1}`, `if;`), and one
  without its block (`loop 5`, `try for 1`);
- an infix where a term belongs (`x 3`, `f = 5`, `[,,]`), a prefix without its
  operand (`-..5`), a range without its end (`say (1..)`), and a call without
  its method (`say 5 .`);
- `let`, `temp` and `$::x` with an undeclared variable, and `s{a} b`, which
  misses the assignment operator.

A `has` that stands in no class is now refused before the program runs. It used
to be an error only once it was reached.

A term that is spelled like a keyword works again at the end of a statement:

```raku
my \loop = 3;
say loop;   # 3
```
