# A definite return names its own package's enum value

A routine's definite return value (`method of(--> ASSIGN) { }`) that names a
value of an enum its package declares was resolved by the bare key from the
caller's side. When another loaded module declares an enum with the same key
the lookup found nothing, the spec was taken for a type, and the routine
answered its body's `Nil`: Trait::Traced's `Traced::Variable`,
`Traced::Stash` and `Traced::Attribute` each declare `enum Type` with an
`ASSIGN`, so `$e.of()` was `Nil` inside `Tracee::Bitty.title`.

The return spec of a sub and of a method is now resolved against the
declaring package first: a bare word naming a value of an enum of that
package, or of an enclosing one, becomes its package-qualified spelling
(`Traced::Variable::Type::ASSIGN`) before the definite-return check (#21484).
