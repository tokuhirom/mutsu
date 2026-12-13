# `Metamodel::C3MRO`, `BUILDPLAN`, `MultiMethodContainer` and `REPRComposeProtocol` are composable roles

A metaclass written from rakudo's metamodel roles names them in its `does`
list. mutsu knew `Naming`, `Stashing`, `MultipleInheritance`,
`AttributeContainer` and a few others, but not `C3MRO`, `BUILDPLAN`,
`MultiMethodContainer` or `REPRComposeProtocol`, so
`Inline::Perl5::ClassHOW` died with "Invalid typename 'Metamodel::C3MRO'"
while loading (#21795).

The four join the metamodel role preludes as marker roles, like
`AttributeContainer` and `MethodContainer`: mutsu's native HOW does the work
they name, and a class that composes them gets the role.
