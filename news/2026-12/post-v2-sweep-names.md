# Seven ecosystem distributions load and pass again

A full ecosystem sweep of the development branch found distributions that
v2.0.0 ran and the branch did not. These are fixed:

- A user-defined prefix operator that is a word, such as `prefix:<非>`, no
  longer splits a longer name that starts with it (`非數`). (Chinese,
  ClassicalChinese)
- `Int:D--> Bool` in a signature is the smiley `:D` and the arrow `-->`.
  (GPGME)
- A callback described by a signature, `&cb (Pointer, int32 --> int32)`, can be
  passed to an `is native` method again, and a `Str` parameter of a callback
  takes a NULL as the type object. (GPGME)
- With a relative `$*CWD`, a relative path is joined to it once, not twice.
  (Text::Fortune)
- A parameter's `where` clause runs before its sub-signature takes the argument
  apart, so a multi candidate can use `where` to refuse a value that cannot be
  unpacked. (Test::Fuzz)
- `$obj.hash .= grep: {...}` on an attribute declared `%.hash{Any}` keeps the
  key objects. (Math::Symbolic)
- A method, submethod or regex declared twice in one class is reported with its
  file and line again, at the name of the second declaration. (EEL)
- `.slurp` of an `IO::Handle` subclass with its own `READ` answers the bytes
  unless an encoding was set, and with `:bin`. (GPGME)
