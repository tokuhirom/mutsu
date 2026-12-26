# `|`, `&` and set operators bind tighter than `..`, `but` and `cmp`

mutsu read `1..3 | 5` as `(1..3) | 5`. It now reads `1..(3 | 5)`, as Rakudo
does, and the same goes for `&`, `^`, `(|)`, `(&)`, `(-)` and the other set
operators next to `..`, `but`, `does`, `cmp`, `leg` and `<=>`. `?|` and `?^` are
additive operators now and `?&` a multiplicative one. Two operators of the
`..` level in a row (`1 .. 2 cmp 3`) are refused with
`X::Syntax::NonAssociative`.

A private method can be declared with `proto` (`proto method !p($x) { ... }`).
`f = 3` where `f` is no variable, `pi = 3`, `/<1>/`, `my @a is array` and
`my $x is int` report the errors Rakudo reports.
