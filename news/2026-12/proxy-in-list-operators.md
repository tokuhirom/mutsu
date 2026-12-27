# List operators read what a Proxy fetches

`|$proxy`, `$proxy »+» 1`, `$proxy».method`, `[Z+] $proxy, ...`,
`my ($x, $y) = $proxy` and `@a[0, 1] = $proxy` work on the list or hash the
Proxy (an `is rw` method that answers one, for example) FETCHes; they used to
treat the Proxy as one item.
