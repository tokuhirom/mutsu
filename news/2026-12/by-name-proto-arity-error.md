# A multi call its proto's arity refuses gives the proto's binding error

Rakudo binds a multi call against its `proto` before trying any candidate. When the
proto's arity refuses the arguments, the error is the proto's own
(`Too few positionals passed; expected 2 or 3 arguments but got 1`). mutsu said
`Cannot resolve caller` and listed the candidates whenever such a call reached a
by-name dispatch at run time: through `&h`, or with flattened arguments
`h(|@args)`.

The no-match error now checks the family's declared proto first. It uses the arity
helper #20221 added for dispatchers that outlive their scope. The check runs only on
the error path, so a call that dispatches pays nothing for it. A proto that takes a
capture (`proto q(|)`) refuses nothing, and a family without a proto still raises
`X::Multi::NoMatch`.
