# An element `:=` keeps a bound alias on its original container

`my $n := @a[0]; @d[0] := $n` (or `@d.BIND-POS(0, $n)`, `%d.BIND-KEY(k, $n)`)
detached `$n` from `@a[0]`: a later `$n = 7` changed `@d[0]` but not `@a`. The
element bind looks its source's container up in the env by name, and a bind
declaration seated on an env-free slot had put the element's container only in
the slot, so the bind promoted a fresh cell instead. The source variables of an
element bind now count as by-name readers, so their slots stay mirrored.

BinaryHeap's heap construction (a sift-down over bound elements) is correct
again; its whole suite matches rakudo (#22443).
