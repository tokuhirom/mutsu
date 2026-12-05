use Test;

# `samewith` is lexical: written in a block inside a routine, it re-dispatches
# that routine, wherever the block runs (#20311).

plan 5;

sub g($n) { flat (1, 2).map: -> $v { $n > 0 && $v == 2 ?? samewith($n - 1) !! "$n:$v" } }
is-deeply g(1).List, <1:1 0:1 0:2>, 'in a .map callback';

sub f($n) { flat (1, 2).hyper.map: -> $v { $n > 0 && $v == 2 ?? samewith($n - 1) !! "$n:$v" } }
is-deeply f(1).List, <1:1 0:1 0:2>, 'in a .hyper.map callback';

sub h($n) { await start { $n > 0 ?? samewith($n - 1) !! 'done' } }
is h(2), 'done', 'in a start block';

sub nested($n) { (1,).map({ (1,).map({ $n > 0 ?? samewith($n - 1) !! $n }) }).flat.head }
is nested(3), 0, 'in a block nested in a block';

multi m(Int $x) { (1,).map({ samewith($x.Str) }).head }
multi m(Str $x) { "str $x" }
is m(5), 'str 5', 'a multi re-dispatches from the top';
