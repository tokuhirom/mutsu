# A rebind after `$t := 5` makes `$t` writable again

The fused `$t := $u` slot bind (ADR-9291 N2) skipped the readonly registry. After
`$t := 5` the registry says `$t` is immutable, and the general bind clears that when
`$t` is rebound to a container. The slot bind did not, so `$t := 5; $t := $u; $t = 1`
inside a loop died with "Cannot assign to an immutable value". The slot bind now leaves
such a bind to the general store, and debug builds check that the general store never
leaves a verdict the slot bind would have skipped.
