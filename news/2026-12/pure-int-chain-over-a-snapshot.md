# A pure Int grep then map over a Range runs as two bulk loops

`(1 .. 200_000).grep(* %% 3).map(* + 1).sum` pulled its chain one element at a time: the
downstream `.map` asked the upstream `.grep` for one match, ran a one-element chunk, and
repeated, about 66,000 times. Raku++'s `arrayops` kernel spent most of its time in that
per-chunk setup.

A chain whose two callbacks are total, side-effect-free Int expressions (`$_ OP constant`,
`vm_map_grep_pure`) already ran as two bulk loops when the grep read an Array of Ints. It now
also does when the grep reads an immutable snapshot of Ints (a Range, or a Seq materialized at
the call): nothing can change the elements between the two loops, and neither callback can
observe the order. `arrayops` went from 61 ms to 20 ms (rakupp 5.12: 30 ms).
