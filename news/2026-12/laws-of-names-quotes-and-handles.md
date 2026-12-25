# Names, quotes, exceptions and file handles closer to the laws

More laws of the RakuLaws suite hold (#23513, #23520):

- `/b$/.raku` and `/b$/[0]` parse: the `/` after a trailing `$` ends the regex.
- An unclosed quote reports the line it starts on, also for `｢…｣`.
- `my (\e, \f) := …` hides the constants of those names in its scope.
- `X::TypeCheck::Binding::Parameter` has a `.symbol`, `X::Undeclared` a `.what`.
- `lines($fh, 0)` and `words($fh, 0)` read nothing, `.lines`, `.get` and
  `.words` read UTF-16 files, `.dir(test => none(…))` asks the junction about
  each name, and closing a closed handle is `True`.
