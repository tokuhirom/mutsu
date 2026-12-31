# A sigilless or constant declaration ends before `and`, `or`, `andthen` and `==>`

The loose operators bind looser than the `=` or `:=` of a declaration, so
`my \z = $w and 5` declares `z` with the value of `$w`. mutsu took the whole
rest as the initializer for a sigilless name and for `constant`, and `z` was 5
without a word:

```raku
my $w = 3;
my \z = $w and 5;            say z;   # 3 (was 5)
constant c = 1 or die;       say c;   # 1
```

`my $x = …` was right already. A declaration with such a tail also works under a
statement modifier and as the first part of a `loop (…)` header, and a `Seq`
that a loose operator tested for truth can still be read.

A constant with a tail and a statement modifier, `constant z = 1 or f() if $c`,
has its value at compile time too; the modifier decides about the tail alone.
