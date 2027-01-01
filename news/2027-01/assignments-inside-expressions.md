# Assignments and declarations inside expressions

Comparing 2,499 programs that put an assignment or a declaration in every place
of a program with Rakudo showed these differences, which are fixed:

- `my $d .= new(1) or die`, `my @a .= new && f` and any other infix after a `.=`
  declaration were syntax errors. So was `[my @a .= new(1, 2),]`.
- `my $r = do my $x = 1, 2` declared `$x` in a scope of its own, and the variable
  was lost. The same with `do my @a .= new(...)` and `do my @a = 1, 2 if $c`.
- `my $r = do @a = 1, 2` gives the array, not the list assigned to it.
- `do { $x .= succ, 5 }`, as the last statement of a block or a sub, is the whole
  list and not only the `5`.
- `my @v = 1..*; [@v]` was an empty array. It is a lazy array now.
- `@v = lazy 1, 2` as an expression in a routine made `@v` a `Seq`.
- `my &f = { 1 }, 2` assigns the list, so the type check fails.
- `loop (my $i = 0, my \s = 7; ...)` declares `s`.
