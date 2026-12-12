# `.can` on a code object finds `Routine.cando`, `Block.WHY` and `Mu.WHY`

`&f.can('cando')` now lists both of rakudo's `cando` methods, and
`&f.can('WHY')` lists `Block`'s and `Mu`'s (#20624). `Routine.cando` answers the
candidates of a routine's whole multi family that bind a capture; the new
`Code.cando` row answers only the code object itself when its own signature
binds, which is what a block reaches. `.WHY` gained `Mu` and `Block` rows that
share `Interpreter::dispatch_why` with the `.WHY` call, so `Int.can('WHY')` and
`Block.^lookup('WHY')` find the method as rakudo does.
