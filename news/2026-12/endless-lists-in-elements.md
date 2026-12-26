# An endless list can be assigned to an element

`%h<z> = (1..Inf).map(* + 1)` died with "Cannot coerce an infinite lazy list to
a strict list". The element now holds the lazy list, as a scalar does, and a
`gather` assigned to an element runs when it is read.
