# `::('P')` in a method finds the class's nested types

`class G { class P { }; method go { ::('P') } }` found nothing in mutsu: the
indirect lookup tried the running package, and while a method runs that is
its caller's package, not `G`. rakudo installs a nested `our` class in the
class body's lexical scope too, so the method sees it by its short name.
Build::Graph relies on this in `from-hash`, which rebuilds its nodes with
`::(%value<type>.tclc)` (#21865).

The lookup now also tries the method's class and the packages enclosing it,
for a declared class, role, enum or subset.
