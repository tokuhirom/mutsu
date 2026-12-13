# eqv reads an itemized lazy .list element

`eqv` reifies an element that is a List reifying as it is read (the `.list`
of a not-yet-run `.map`), but only when the element was the List itself. An
itemized one, such as a hash value read back through `*<key>`, was compared
against its still-empty store, so `my $l = (2, 4).map(* + 0).list;
($l,) eqv ((2, 4),)` was `False` where Rakudo says `True` (#21724).

The element is now looked through its Scalar before the reify. MCP::Server's
`t/17-modern-interface.rakutest` passes again.
