# Declared operators keep their precedence next to every built-in one

An operator declared with `is tighter`, `is looser` or `is equiv` now takes its
place between any two levels of the built-in operators, as in Rakudo:

```raku
sub infix:<xy>($a, $b) is looser(&infix:<||>) { "[$a $b]" }
say (1 xy 0 || 5);     # [1 5]
```

Before, only some of the levels were known, and an operator relative to
`||`, `==`, `..`, `|` or `(|)`, for example, could group with the wrong operands.

- Several operators of one level follow the associativity of the next one:
  with `±` as `equiv(&infix:<+>) is assoc<right>`, `1 - 2 ± 3` is `1 - (2 ± 3)`.
  A non-associative operator after another of its level is refused.
- A word prefix with `is looser` takes the operands its level allows.
- Code in an `EVAL` knows the precedence of the operators around it.
- The error about `tr/a-c/` points to the place Rakudo points to.
