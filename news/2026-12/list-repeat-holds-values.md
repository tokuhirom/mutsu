# `$list xx 2` repeats the list, not its container

`my $l = (1, 2); $l xx 2` gave `($(1, 2), $(1, 2))`: each repetition kept the
itemization of the variable. As in rakudo, a counted `xx` now holds the plain
values. Two related differences are gone too: `$code xx 2` holds the code
object instead of calling it, and an endless `$x xx *` reads `$x` when an
element is pulled, so it sees a later assignment.
