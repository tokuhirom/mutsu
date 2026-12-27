# More rows of Rakudo's own tests: regex arrays, `.trans` markers, signature declarations

These programs now behave as they do in Rakudo:

- What follows an interpolated array in a regex is matched after every element
  that is tried: `"abcd" ~~ /||@a d/` with `@a = <a ab abc>` matches `abcd`.
- `<(` and `)>` in a `.trans` pattern say which part is replaced, and
  `tr/\d/./` is refused, since a transliteration takes characters, not classes.
- Smartmatching against a `Match` answers that `Match`, and an instance of a
  subclass of `Int` is compared by its value.
- `use lib` in a class or module, a class, role, subset or enum named in a
  pseudo package (`class MY::Foo`), `QUIT -> $e { }`, `my :(5) = \(5)`,
  `my :(5);` and `.foo := 3` are compile errors.
- `$x R//= *` and `@a Z= *` warn that the closure is unused, and `use fatal`
  makes the worry about `* > 0 && * < 9` an error.
- `*&c` takes one block, and the type of a `Str:D @a` parameter is
  `Positional[Str]`.
- `@a[1;**]` of a shaped array takes all the dimensions that are left.
- An exception nothing catches in a `Thread` ends the program with status 1.
