# A `my regex` belongs to the scope it is declared in

`my regex g { ... }` is a lexical `&g`. A regex written in its scope now keeps calling that very `g`
wherever it is matched: from a method of a class declared in the block, after the block has ended,
and where another `g` is in scope (#24596).

```raku
my $o; { my regex g { a }; class K { method m { "a" ~~ /<g>/ } }; $o = K }; say $o.m;
# ｢a｣
#  g => ｢a｣      (before: No such method 'g' for invocant of type 'Match')
```

The rules of a grammar declared inside the block do the same. `MY::<&g>` lists a `my regex`, and
`my multi regex` parses; as in Rakudo, it joins no dispatcher.

In a grammar with a `my token c`, `<c>` was taken for a call of the token everywhere in the text of a
rule. `$<c>` in a code block answered `Nil`, and `'<c>'` or `"<c>"` in a string became another
string. Only a rule call is one now.

`regex { a };` as a statement of its own matches nothing; it is a routine, not a match against `$_`.
