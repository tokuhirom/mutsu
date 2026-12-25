# Wrong code is refused with rakudo's words, and at its line

Code that rakudo refuses while compiling now gets rakudo's message, exception
class and position (#24167). Some of it used to run, and some died with a long
list of what the parser had expected:

- Perl and C spellings: `1 ? 2 : 3`, `$a . $b`, `$h->[0]`, `foreach`, `undef`,
  `rand(5)`, `<STDIN>`, `y///`, `qr//`, `do { } while`.
- `1 ?? 2`, `1 ?? 2 : 3` and `1 ?? 2,3 !! 4`.
- An operator without its right side (`$x += ;`, `1 .. ;`) and `5 ! 3`.
- `say , 1`, which printed `1`.
- A closing bracket nobody opened, and `sub f($x { }`.
- `use strict 1`, `use lib;` and `use v7`.
- `"a{ 1 + }b"`: a closure in a string that does not parse is a compile error.

An undeclared variable is reported at its own line and column. The worry about a
leading 0 (`0777`, `089`) has rakudo's text and points at the number.

The unknown routine `local` is no longer accepted.
