# A closure in a role method sees the class's copy of a role body aggregate

A role method reads the role body's `my @a` / `my %h` from the composing
class's copy, but a closure made inside it (a `grep`/`map` block, an
anonymous `sub`) runs under the role's package and read the role's own,
separate container instead. So
`role R { my %h; method ks { %h.keys.grep({ %h{$_}:exists }) } }` found
nothing in a class that had stored keys (#21714). A `my $x` was unaffected:
it is a shared cell.

The package-lexical lookup now prefers the composing class's copy when the
running closure's creator record names that class beside the role.
MUGS::Core's `UIRegistry.known-uis($moniker)` answers again.
