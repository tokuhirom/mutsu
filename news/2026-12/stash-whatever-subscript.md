# `Pkg::{*}` lists a stash's values

`enum abc ("a".."z"); say abc::{*}` printed `Nil`, and `P::{*}` on a
package answered `Nil` too. A stash is a Map of its symbols, so the whatever
subscript now answers every symbol's value, as rakudo does: the enum's
values, or a package's variables and routines (#22797).
