# .VAR on a given or for topic stays inside the block

Reading `.VAR` of the topic inside a `given`, `with` or `for` block no longer overwrites the enclosing `$_` (#20049):

```raku
$_ = (1, 2); given (3, 4) { $_.VAR }; say $_.raku;   # $(1, 2)
$_ = 5; for 7, 8 { $_.VAR }; say $_;                # 5
```

These blocks keep their topic in a hidden slot. The `.VAR` reflection reads its receiver by name, so the call site publishes the slot's binding under `_` first. That publication was never undone, so the block's topic took the outer `$_`'s place. A slot that only borrows the name is now published for the call alone (`publish_reflected_binding` / `unpublish_reflected_binding`).

A `given` topic bound to a value rather than a container has no `Scalar`, so its `.VAR` is the value itself, as in rakudo. `given 3 { .VAR.^name }` is `Int`, `given (3, 4)` is `List` and `given @a` is `Array`. A topic over a variable or an element still reflects that container.

`given (my $x = 3)` now aliases `$x` rw, as `given my $x = 3` already did. The parentheses used to hide the declaration.
