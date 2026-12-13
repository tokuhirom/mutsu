# A metaclass built from rakudo's metamodel roles compiles

`Metamodel::C3MRO`, `BUILDPLAN`, `MultiMethodContainer` and
`REPRComposeProtocol` were not roles in mutsu, so a metaclass that names them
in its `does` list did not compile. They are now composable roles, and the
metamodel roles declare rakudo's private attributes (`@!parents`, `@!hides`,
`@!attributes`, `%!attribute_lookup`, `$!shortname`, `$!composed_repr`, ...),
which such a metaclass binds and reads directly. `List.FLATTENABLE_LIST`
answers the list's elements. Together these let `Inline::Perl5::ClassHOW`
load (#21795).
