# Scopes, EVALs and routines that leave their block

More laws of the RakuLaws suite that hold on Rakudo now hold on mutsu (#24491):

- A multi family that left its scope, with candidates that unpack their capture
  (`multi f(|c(Int $a))`), refuses an argument no candidate takes with
  `X::Multi::NoMatch`. It called the last candidate.
- `is DEPRECATED(EXPR)` evaluates its argument on a `my sub` inside a routine
  or a pointy block too.
- `<Order x>.grep("Order")` matches the string. A string that spells the name
  of an enum type was taken for the type.
- A `use` in a block of an `EVAL`ed unit finds what an earlier `use lib` of the
  unit added, and `sub EXPORT` is found after another statement on its line.
- `$?PACKAGE` in an `EVAL`ed `unit module` is that module.
- Operators and imports of the enclosing block are visible in `try EVAL '…'`,
  and a block's own `postcircumfix` in a closure that the block returns.
- `say if;` calls a routine that the program declared as `sub if`.
- `.comb` of an `IO::Path` or `IO::Handle` accepts a regex that interpolates a
  variable (`$file.comb(rx/$q/)`). It found nothing.
- `.grabpairs` on an empty `BagHash` or `MixHash` is `Nil`.
- A placeholder in a method (`method at { @_[0] }`) is reported with its text.
  The report said only `X::AdHoc`.
- `%h<k>:!delete:exists:!kv`, and `:exists` with any other `:kv` or `:p` next to
  a false `:delete`, answers for one key as it does next to a `:delete`.
- There is one `CompUnit::Repository::FileSystem` for a directory, wherever
  `.new` is called, and its relative `:prefix` goes by `$*CWD`.
