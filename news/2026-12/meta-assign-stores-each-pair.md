# `X+=` and `Z+=` store each pair before the next one

- `my $a = 1; ($a, $a) X+= 1` gives `$a` 3. All results were computed first, so a target that the
  left side names twice was stepped once. The same holds for `Z OP=`, for `X[&f]=`, for an operator of
  the program, and for `(@a, @a) >>[&f]=>> 1`.
- `(temp @o[$i++].x) += 9` and `(temp g().x)++` run `$i++` and `g()` once.
