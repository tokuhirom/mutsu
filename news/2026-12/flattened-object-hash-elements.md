# `f(|%h)` passes the elements of an object hash

A `*%o` that collects a flattened object hash (`my %h{Any}`) or is declared
`is raw` now holds the hash's own elements, so `%o<x> = 7` reaches `%h`. The
values of a flattened `Map` are in no container, and assigning one is an error.
