# A keyword glued to a paren calls the sub of that name

```raku
sub f(*@a) { @a }
sub with($x) { 41 }
say f with(1), 2;     # [41 2]; was a parse error
sub gather($x) { 42 }
say gather(1);        # 42; was an empty Seq
```

As in rakudo, a keyword directly followed by `(` is the name of a routine.
mutsu now follows this for the statement modifiers in an argument list
without parens (`if`, `unless`, `for`, `given`, `when`, `with`, `without`,
`while`, `until`), for `try`, `gather` and `react`, and for a user's own
`start`, `quietly` and `sink` (#23216).
