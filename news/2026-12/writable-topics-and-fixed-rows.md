# Writable parameters of topics, rows of fixed arrays

- `given f() <-> $x`, `with` and `if` refuse a topic that is only a value, as
  they refused a literal.
- `%h<a> ~~ -> $x is rw { $x = 3 }` writes the element.
- `my @a[2;2]; @a[1][7] = 4` and `my @j[2;*]; @j[2].push(4)` are refused.
- `sub f(--> Array[int])` refuses an `Array[Int]`.
- `temp (@a[0]) = 5` works. An adverb inside the operand of `temp`
  (`temp f(@a[0]:exists)`) no longer stops the compiler.
- `%h<a>.VAR.name` of a missing element of `my %h{Str}` is `element of %h`.
