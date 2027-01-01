# Reading `@a[$i;$j]` is about 2.5 times faster

A subscript with several integer indices walks straight to a number, string or
`Bool` in the array: 200 to 250 ns instead of 550 to 650. `cas(@a[$i;$j], …)`
with integers got the same treatment.
