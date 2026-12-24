# Routines answer `.is-pure`, `.nodal`, `.DEPRECATED` and `.is-hidden-from-backtrace`

- A routine or method declared with one of these core traits has the method of
  that name, as in Rakudo, and a routine without the trait has none.
  `.DEPRECATED` answers the message. Core routines and methods that Rakudo marks
  answer too (`&sin.is-pure`, `List.^lookup('elems').nodal`).
- A user trait with an argument on a class in a routine or a loop
  (`for 1..3 { my class C is rec(1) { } }`) is applied once, not on every entry
  (#23411).
