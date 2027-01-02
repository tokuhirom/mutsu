# Code made by `EVAL` sees later changes of a `my &f`

A sub, closure or class made by an `EVAL` kept the value a `my &f` of the code
around it had during the `EVAL`. It now shares the variable, as it did a `$`
variable already: a later `&f = { ... }` reaches it, and one that it makes
reaches the code around the `EVAL`. This also holds for a `&f is copy`
parameter.
