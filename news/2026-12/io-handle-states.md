# `IO::Handle` says which method a closed, binary or unopened handle refused

`$h.get` on a closed handle died with "Cannot do 'handle operation' on a closed
handle", one that was never opened with "Expected IO::Handle", and a `:bin`
handle answered text. Now, as in Rakudo:

- The text methods (`get`, `lines`, `words`, `comb`, `say`, `print-nl`, ...) and
  the subs `get`, `lines` and `words` name themselves, with `X::IO::Closed` for a
  closed or unopened handle and `X::IO::BinaryMode` for a binary one.
- `.eof` is `True` there, `.flush` fails, and writing a handle opened for
  reading (or the reverse) gives the "Bad file descriptor" text.
- `.lock` says why a lock is impossible, and an unknown `:mode` is refused.
- `.gist` and `.raku` show the path and the settings the way Rakudo does.
- `.read` without a count reads 65536 bytes, `.read(0)` none, `.seek` answers
  `True`, and `.Supply` starts at the position of the handle.
- The type object is refused with `X::Parameter::InvalidConcreteness`.

A pipe opened for reading answers `.t`, `.nl-in`, `.nl-out`, `.out-buffer` and
`.flush`, and says so when it is written to. `IO::Path.user` and `.group` exist,
`srand` answers the seed, and `5.round(0)` is a division by zero.
