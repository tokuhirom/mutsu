# A BEGIN uses an operator declared `is assoc` at parse time

An operator routine declared with `is assoc<left>` or `is assoc<right>` no longer keeps a
parse-time `BEGIN` in the BEGIN-time prologue (#20166, ADR-20414). This applies to a `BEGIN`
that uses the operator, and to every `BEGIN` after the declaration when the operator is
declared inside a routine or a block.

The parser records the operator's precedence as an internal routine trait. The prologue-effect
check and the parse-time install took it for a trait the program wrote, whose registration could
run code. It is now treated like the decl-order stamp a `multi` carries. The install registers it
with the routine, so the `BEGIN` sees the right associativity, in a reduction too.

```raku
my $r;
sub infix:<cat>($a, $b) is assoc<right> { "($a$b)" }
BEGIN $r = [cat] 1, 2, 3;
say $r;   # (1(23))
```

An operator declared `is equiv`, `is tighter` or `is looser` still keeps its `BEGIN`. In
`t/control/begin-prologue-inner-calls.t`, 27 nested BEGINs are now kept, down from 28. The next
blocker is a nested `BEGIN` that calls `EVAL`.
