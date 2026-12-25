# The body of an exported class in a block runs once

`{ my class C is export { say 1 } }` printed `1` twice, and so did a class in a block that has the
name of a core type (`{ class Label { say 1 } }`): its export is made at compile time, from a copy
of the declaration that ran the body as well. The copy declares only the type now, and sees what a
`use` beside the class imports (#23893).
