# `.^roles` keeps the argument values of a role

For `class A does R[3]`, `A.^roles[0].^role_arguments` answered a type object
named `3`, and `A.^roles[0] === R[3]` was `False`: a class recorded its roles by
name alone. It now records the argument values as well, also for a role mixed
into a value (`5 but R[6]`) and for a role that a composed role does.

A role that passes its parameter on (`role S[$n] does R[$n, 2]`) was listed
twice, once with the variable's name in it. It is listed once.
