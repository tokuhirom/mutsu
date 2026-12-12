# A custom Scalar descriptor hooks every store

`nqp::bindattr($var, Scalar, '$!descriptor', $desc)` now works the way
rakudo's Scalar container spec does (ADR-20492, Amendment 1). A descriptor
that is not one of the standard `ContainerDescriptor` classes becomes the
hook of the container's constraint record, and every store through the
container runs the descriptor protocol: the value is type-checked against
`$desc.of` (failing with `X::TypeCheck::Assignment` naming `$desc.name`),
bound, handed to `$desc.assigned`, and the container's descriptor becomes
`$desc.next`. `nqp::getattr` of `'$!descriptor'` answers the bound
descriptor, or a standard view of the cell's facts.

A declaration whose user trait binds such a descriptor gets it on its own
container: `Variable.var` answers the declaration's cell, the nqp attribute
ops take a celled `$` operand as its container, and each entry of a block
or routine clones the static cell's descriptor into its fresh container, as
rakudo's per-entry Scalar clone does. `$x++` on a hooked container goes
through the protocol too. A descriptor bound at run time onto a plain
lexical is not consulted, which matches rakudo.

Trait::Traced's `my $foo is traced` now reaches its tracing descriptor.
