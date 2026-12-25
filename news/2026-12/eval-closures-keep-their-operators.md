### Closures of an `EVAL` keep its subs and operators

A closure that an `EVAL` returns calls the subs, operators and imported
routines of that `EVAL` after it has ended, and a closure of a block does the
same with an operator the block declares, also under a metaoperator such as
`[§]` or `»§«` (#23952):

```raku
my &k = EVAL 'sub infix:<§>($a, $b) { $a * 100 + $b }; -> { 1 § 2 }';
say k();          # 102, was "Two terms in a row"
sub h { 1 }
my &j = EVAL 'sub h { 42 }; -> { h() }';
say j(), h();     # 421
```

An `END` in an `EVAL` also finds the routines that the `EVAL` imported.
