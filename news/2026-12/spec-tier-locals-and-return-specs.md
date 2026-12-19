# Specializing tier: `my` scalars and return specs in compiled bodies

The specializing tier's compiled bodies (ADR-22739) now take a method's own
`my` scalars (untyped, declared in the body) and its return spec. A `my`
lives in the run's own locals, starting as `Any`. A `--> Nil` spec makes the
result `Nil`; a nominal spec such as `--> Node:D` or `--> Int` runs the
frame's return check the first time a result of a kind arrives, and remembers
a kind whose class or core type alone decides the check, so later results of
that kind skip it. A failing check bails, and the frame reruns the call and
reports the error.

A method computing three `my` values and storing one attribute went from
14.1k to 5.4k instructions per call (callgrind, the loop's own cost
subtracted).
