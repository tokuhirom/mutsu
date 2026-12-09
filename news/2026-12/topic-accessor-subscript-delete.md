# Subscript writes through an accessor on a `for` topic

`for @objs { .ops{$k}:delete }`, `.ops{$k} = $v` and `.ops<a>++` died with
"No such method 'ops'". The internal lvalue routines these lower to keep their
arguments' containers, so a `for` topic reached them as the element cell it
aliases, and the accessor call was dispatched on the cell instead of on the
object. They now read the invocant through the cell.

An interior `.attr[$i]:delete` through an accessor now goes through the one
`DELETE-POS` routine. The slot becomes a real hole: it reads `(Any)` (or the
element type) and `:exists` is False. Before, it was left holding `Nil`.

Found in Alma's `Alma::OpScope.install` (REA sweep #20342). The next blocker
there, a `my @n := @!attr` binding that a `for @n { .meth }` loop breaks, is
#20674.
