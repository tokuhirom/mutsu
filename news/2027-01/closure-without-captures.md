# `.map` and `.grep` over short arrays are faster for simple blocks

A block that only computes on its element, such as `{ $_ + 1 }` or
`{ $_ > 2 }`, now runs without a call frame when the array is too short for a
native loop, and in built-ins that call it (`.first`, `.sort`, `.reduce`) also
for `Num`s and comparisons.
