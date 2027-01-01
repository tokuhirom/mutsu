# Small closures that write an outer variable run without a call frame

A block such as `{ $n++ }`, `{ $sum += $_ }` or `{ $last = $_ if $_ > $last }` had a call frame and a table of names built around it for one addition. When its body only computes on numbers and assigns to scalars it captured, the block now runs directly on its arguments and the captured variables. A value it cannot compute with leaves the variables untouched and goes to the ordinary call.
