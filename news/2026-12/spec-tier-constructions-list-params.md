# Specializing tier: constructions and list parameters in compiled bodies

ADR-22739 stage S3, third slice. A compiled body of the specializing tier
now builds objects with `Class.new(k => v, ...)` when every argument is
named: through the Pair-free construction lane for a class with no BUILD or
TWEAK, and through the default-constructor lane, from the Pairs the call
site would build, for a class with one. A miss stops the run, and the
method's frame runs the construction itself.

A positional parameter that holds a list or an array is bound as the frame
binds it, in its read-only Scalar, so a compiled body passes it on as one
item. A plain object may now be stored into an untyped attribute.

With these, every method of the leftist-heap fixture runs compiled:
`benchmarks/spec-tier/leftist-heap.raku 2000` went from 4.71G to 3.51G
instructions (-25%; the previous slice had reached 4.03G).
