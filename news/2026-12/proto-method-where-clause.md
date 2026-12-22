# A `proto method`'s `where` clause is checked

A `{*}`-only `proto method` never bound its own signature, so a `where` clause on its parameters never ran and a call it should reject reached a candidate. As in rakudo, a proto whose signature has a `where` clause now binds it (nominal types included) and a failing clause is an `X::TypeCheck::Binding::Parameter`; a clause's write to an outer variable persists. A proto signature without a `where` is still not bound.
