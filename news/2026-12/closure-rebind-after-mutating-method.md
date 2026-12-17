# A closure's `:=` rebind is seen after a mutating method call

A mutating method call (`.pop` on an Array subclass, a `handles`-delegated
call) on a variable stored the updated object over the variable's binding
cell. A later `:=` rebind from a closure then never reached the frame that
owns the variable, which kept the old object. ArrayHash's tests died with
`No such method 'key' for invocant of type 'Pair'` (#22557).
