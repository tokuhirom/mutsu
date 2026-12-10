# A class that does a user role composes at parse time

A class whose header (or body) `does` a user role the program's parse already
composed, and whose body only declares, now composes at parse time too, as
rakudo composes it at its closing `}`. So does a role that `does` such a role
(`role Mid does Base`). A later `BEGIN` reaches the class, the methods its
roles gave it and its type relations, instead of being kept in the BEGIN-time
prologue.

A core role (`Iterator`, whose default methods come from a prelude the unit
declares after the parse) and a role name that a scope around the class binds
lexically (`my role R`) keep the run-time registration.

This is slice 1 of #20911, which the role-body slice builds on (ADR-20414,
carrier #20166).
