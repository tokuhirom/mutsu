# An imported `multi` with a `proto` is dispatched by the VM

Calling an imported family that has a `proto` and several candidates went
through the interpreter's general function call every time, which matched each
candidate anew and could run a candidate's `where` more than once per call.
Such a call now takes the VM's own route for `Pkg::name` and reuses the winner
it remembered for the argument types.

A `where` on a `:D` parameter of a `{*}` proto is also enforced now:
`proto f(Int:D $a where * < 10) {*}` used to accept `f(50)`.
