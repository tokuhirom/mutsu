# A nested class's attribute trait sees the routines its argument names

Since #22004, the attribute traits of a class declared inside a block run once, in the
class's compile-time shell. That shell evaluated the trait's argument before the block
and the class body had installed their routines. So `has $.x is entry(:&coerce)`
(PDF::COS::Tie) handed the trait Nil instead of the class-body `coerce` multi. The shell
now runs only traits whose argument is a constant. A trait with an argument expression
runs when the class is registered in place, as it did before. This fixes PDF
`t/cos-tie-entry.t`. Fixes #22198.
