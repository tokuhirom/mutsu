# Each `my $`, `my @` and `my %` is a variable of its own

All anonymous variables of a sigil shared one variable, so a second one
overwrote the first: after `$a := my $ = 1; $b := my $ = 2`, `$a` was 2. Each
declaration now makes its own, in blocks, loops, subs, call arguments and
captures as well.

- `(my $).VAR.name` and `(my @).name` answer a name such as `$ANON_VAR_2`, as
  in Rakudo.
- `f(my $ = 1)` can be written by an `is rw` parameter, and so can the elements
  of `\(my $ = 1, my $ = 2)`.
- `our $` is refused: "Cannot declare an anonymous 'our' scoped variable".
