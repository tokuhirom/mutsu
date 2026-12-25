# Errors say more precisely where they happened

- A backtrace calls a method value a method, a regex a regex and an anonymous `sub` a sub, and marks
  the block of a `start`.
- `$p.result` on a broken promise reports the line of that call next to the line where the promise's
  code died, and the exception has `.result-backtrace`.
- `X::TypeCheck` has the parts its message is made of: `.explain`, `.operation`, `.gotn`,
  `.expectedn` and `.priors`.
- After a syntax error in a module, `$!.filename` is the module's file, also for `require "file"`.

A `BEGIN` that needs a module could run later than it should on the first run, while the module was
not in the precompilation cache yet. The declarations of the module leaked into the program that was
being parsed. The first run now behaves as the later ones do.
