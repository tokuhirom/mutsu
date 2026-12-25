# `my @x = @a.kv.map(-> $i, $v { ... })` runs in compiled method bodies

The specializing tier (ADR-22989) now takes more of the statements that numeric
code is written in, so that a method runs to its end without an interpreter
frame:

- `my @x = @a.map(-> $v { ... })` and `my @x = @a.kv.map(-> $i, $v { ... })`,
  when the block only computes a value. The block's compiled body runs once per
  element; no closure, `.kv` list or `.map` list is made.
- A `my @x` or `my %h` that a closure captures, and one that two branches
  declare under the same name.
- A call with named arguments of another module's sub
  (`Math::Tools::lengths(%b<min>, %b<max>, :!mid)`).
- `lt`, `le`, `gt`, `ge`, and `eq`/`ne` between two variables or a variable and
  a string.
