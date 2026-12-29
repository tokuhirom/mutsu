# Compiled bodies for a second set of argument types

A method, sub or closure that is called with `Int`s and later with `Num`s now
has a compiled body for each. Before, the body was compiled for the types of
the first calls, and every call with other types ran interpreted. A third set
of types still does.
