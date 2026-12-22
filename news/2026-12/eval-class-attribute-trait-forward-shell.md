# A class in EVAL evaluates attribute traits after the statements before it

In `EVAL`, the forward declaration of a class evaluated its attributes' `is default(...)` and `is required(...)` arguments before the statements ahead of the class had run, so a constant they read was still undefined and an uninitialized-value warning was printed. The forward declaration now leaves them to the class's real declaration.
