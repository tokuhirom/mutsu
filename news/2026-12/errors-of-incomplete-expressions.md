# A word is a pair's key only on the line of its arrow, and code that breaks off names what is missing

`pi`, a newline and `=> 5` made the pair `"pi" => 5`. rakudo quotes the word only
when the arrow follows on the same line, so the key is the number, and an undeclared
word there is an error. A name that an arrow does not quote is now also evaluated as
the key of a hash composer (`{ E::a => 5 }`).

The error of code that breaks off now names what rakudo names, at the same place
(#25208):

- `my %h = b => ;` finds the arrow where a term belongs.
- `while foo { }` with an undeclared `foo` says that `foo` took the block.
- `sub f($a = ) { }` is a malformed parameter, and `is default(1 +)` misses a term.
- `my Int Str Num $x`, `my Int Str` and `sub f(Int Str $x) { }` are refused for their
  second type.
- `say 5 :1` was a call with two arguments; `:1` behind a term is an error.
- `$x ++ if 1` reads `if` as a routine, and `%h<a> ++` misses the operand of a `+`.
