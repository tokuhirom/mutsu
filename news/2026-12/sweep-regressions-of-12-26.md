# Sixteen distributions that a sweep found broken

- A type may have the name of the `unit module` it is declared in
  (`unit module Bencode; grammar Bencode { ... }`). It was refused as a
  redeclaration: the rest of a file behind a `unit` declaration is the body of
  the package, a scope of its own.
- A regex matched through its code object (`$s ~~ &r`, `when &r`) sets `$0` and
  `$<name>` to `Match` objects, as a regex literal does. `when &r` called the
  regex instead of matching with it once named regexes got a signature, and
  left the captures unset.
- `$<name>` in a block with its own `$/` (`for @<occurs> -> $/ { $<x> }`) reads
  that one also when the routine around it has a `$/` parameter.
- `.rotor` of an Array that a scalar holds (`$x.rotor(1)`, `%h<a>.rotor(2)`)
  splits its elements. It took the Array as one item.
- A shaped array takes rows that something holds a reference to (`$l[*]`,
  `my $row := @a[0]`).
- A variable bound with `:=` in the body of a loop, or in a block inside one,
  keeps its value when a `take` pauses a lazy `gather`.
- A debug build stopped with an internal error at `our &alias = &routine` in a
  module read from the precompilation cache, when `routine` calls another
  routine of that module (Math::Trig).
- `&[=~=]` and `infix:<=~=>(...)` compare again. The routine was taken for an
  assignment form of `=~` (Iter::Able).
