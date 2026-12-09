# `Foo::«$name»` is an interpolating stash subscript

`Foo::«$key»` with a run-time interpolation was a parse error ("identifier
after '::'"): only a constant spelling such as `OUR::«'&infix:<@~~>'»` was
accepted. Rakudo reads it as the stash `Foo::` subscripted by the quote-word
list, exactly like `Foo::{...}`, so it can be read, assigned to and sliced.
mutsu now parses it the same way.

OEIS uses `OEIS::«$key» = $value` to re-export its keyword enum under the
`OEIS::` package, so `use OEIS` failed to compile (REA-only sweep, #20342).
