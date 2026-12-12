# A role body's sub and its methods share the body's `my @x`

A role body's `sub` that runs before the role is composed, such as an
exported attribute trait applied while the composing class is compiled,
stored into a `my @list` that none of the composed methods ever saw. mutsu
runs a role body once per composition, and the sub had no body variable to
close over at all.

Each untyped `my @x` / `my %h` of a role body declared without an
initializer now has one static container per role. The body's subs close
over it when the role is declared. A composition binds its variable to that
container when something has already stored into it, at the latest when the
class is complete. This mirrors rakudo, where a role specialization clones
the body's static lexpad and so shares an aggregate's storage once the
aggregate holds anything. An aggregate nothing stored into stays per class.
Algorithm::Genetic's `is mutable` mutator registry now works, and all of its
test files pass (#21505).
