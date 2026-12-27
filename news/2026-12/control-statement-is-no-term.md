# A control statement needs `do` where a term stands

`my $x = if $y { 1 }` is refused as Rakudo refuses it: "Word 'if' interpreted
as a listop; please use 'do if' to introduce the statement control word". The
same holds for `for`, `given`, `with`, `without`, `unless`, `when`, `while`,
`until` and `whenever`, on the right of any operator and as the value of a
pair. `default` and `repeat` are undeclared routines there, and in an argument
list the word ends the list: `say(if 1 { 2 })` misses its `)`.

A statement still stands after `do`, `gather`, `try`, `eager` and the other
statement prefixes, and inside `(...)`, `[...]`, `{...}`, `$(...)`, `@(...)`
and a subscript.

A program that declares `sub if($x) { ... }` calls it with `my $x = if 5`.

A return constraint is the end of a signature. `method f(--> 5 6) { }` and
`sub f(--> Int Str) { }` say "Malformed return value (return constraints only
allowed at the end of the signature)".
