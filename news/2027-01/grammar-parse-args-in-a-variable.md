# The arguments of a grammar's start rule may come from a variable

`G.parse($text, :args($capture))` counted a `Capture` in a variable or a hash as one argument: an
empty `\()` made a rule without parameters die with "Too many positionals passed". The sweep found
it with Token::Foreign, which keeps the arguments of a foreign grammar in a hash.

`:args` now follows rakudo in full. The start rule takes what the value's `.Capture` holds, so a
hash gives named arguments; a false value (`Nil`, `()`, a type object) gives none; and a number or a
string dies with "Cannot unpack or Capture".
