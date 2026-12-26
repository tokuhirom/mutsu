# `return-rw` outside of any routine is refused

`-> $c { return-rw $c }` called from the mainline answered its value, and
`return-rw 1` at the top level ended the program with an empty message. Both
now throw `X::ControlFlow::Return` ("Attempt to return outside of any
Routine"), as `return` does. A block that runs after its routine has returned
is refused as well.
