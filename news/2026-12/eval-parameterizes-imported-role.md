# `EVAL 'R[Str]'` with an imported role, and `OUR::{'@a'} = [1, 2]`

Two regressions since v2.0.0 (#24603). An `EVAL` parameterizes a role that the
calling code imported, instead of dying with "Unable to call postcircumfix:<[ ]>
with a type object". An array assigned to an aggregate entry of `OUR::` keeps
all its elements.
