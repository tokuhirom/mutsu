# More of declared operators and heredocs at BEGIN time

- `&infix:<xy=>($x, 2)` works for a declared `infix:<xy>`.
- `&infix:<X+>(3)` and `&infix:<Z+>((1, 2))` return a list, as in Rakudo: a lone
  list holds the operands.
- A metaoperator over an operator without a precedence (`1 Rxy 2` after
  `is equiv(&f)`) is refused, like the operator itself.
- `sub f { q:to/END/ }; BEGIN f; 1` is "Premature heredoc consumption": the
  routine is called before the body of its heredoc is read.
- A variable declared in a heredoc body behind a closed block, as in
  `$v.fmt(my $fmt = '<%d>')`, belongs to the scope the body is written in.
