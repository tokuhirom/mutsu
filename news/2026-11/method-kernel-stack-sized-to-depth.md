# A method kernel's stack is sized to its depth

`run_method_kernel` used to build a 16-slot evaluation stack on every call and drop it again,
even though bench-class's leaf kernels (`describe`, `full-info`) never hold more than four values
at once. Now each kernel records the depth it needs when it is compiled, and the runner gives it a
4-, 8- or 16-slot stack. The array's drop glue disappears from the profile.

Callgrind, profiling build, against the same `main`: bench-class 165.66M → 164.89M Ir (-0.47%).
method-call is unchanged.
