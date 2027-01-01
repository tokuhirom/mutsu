# Loops over the elements a routine hands on run natively again

Since `sub f(@x) { |@x }` hands on the containers of the elements, a loop like `for f(@a) { $sum += $_ }` ran in the interpreter. It is compiled to native code again when the elements are integers or strings: 400 loops over 10 elements take 142 million instructions instead of 218 million (debug build).
