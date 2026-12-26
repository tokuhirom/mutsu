# Calls of closures with loops, arrays and hashes of their own are cheaper

Calling a closure held in a variable no longer pays for a full call frame when
its body has a `for` or `while` loop, uses `+=` or `++` on its own variables, or
declares an array or a hash.
