# Methods that build and fill a hash run compiled to the end

The method specializing tier (ADR-22739) now keeps running through method bodies
that copy their named arguments into a hash and update it in place, such as
Math::NIntegrate's variable transformers. New in compiled bodies:

- `my %r = :@point, :$jac;`, more than one `my %h` on the same variable, and
  named parameters with `is copy`, `Bool:D` or an alias (`:fb(:$full)`)
- `%h<k> = v`, `%h<k>[$i] = v` and `@!a[$i] = v` into an existing element
- `.values.flat(:hammer).any ~~ Callable:D` and `.elems`
- `@fs[$i](@x[$i], %b<min>[$i])`
- all of these in a scope with a `use`, whose operators carry an import check

A `with X { ... }` whose block never mentions `$_` no longer sets the topic up.
