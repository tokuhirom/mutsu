# Stored regex returns reach their defining routine

A regex value now retains the invocation that owns `return` in its embedded
code. Matching it through another routine returns from the defining routine;
matching it after that routine has exited raises a catchable
`X::ControlFlow::Return`.
