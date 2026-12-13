# `&CALLER::LEXICAL::("infix:<op>")` finds the operator the caller imported

A module routine that looked an operator up by name in its caller's scope,
`&CALLER::LEXICAL::("infix:<==>")`, resolved the name in its own scope. An
operator the caller had imported from another module was not found, and the
core operator ran instead. Test's `cmp-ok` looks up its operator this way, so
`cmp-ok $v1, '==', $v2` with a user `infix:<==>` died in `Numeric`.

The indirect spelling now reads the caller's lexical stash, as the literal
`CALLER::LEXICAL::<&infix:<==>>` already did. A name the caller's stash lacks,
such as a built-in operator, resolves as before. Math::Vector3D now passes
(#21615).
