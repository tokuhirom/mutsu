# List operators read what a Proxy fetches

`|$proxy`, `$proxy »+» 1`, `$proxy».method`, `[Z+] $proxy, ...`,
`my ($x, $y) = $proxy` and `@a[0, 1] = $proxy` work on the list or hash the
Proxy (an `is rw` method that answers one, for example) FETCHes; they used to
treat the Proxy as one item.

`%h.clone` gives its copy containers of its own. After `$_++ for %h.values` or
`my $r := %h<a>`, a write to the clone's element also changed `%h`.
The same goes for `$pair.clone`, while a cloned `List` keeps the containers it is
made of.

The warning about an undefined operand of a hyper operator names the variable:
`@a »+» $p` says "Use of uninitialized value $p of type Any in numeric context".
