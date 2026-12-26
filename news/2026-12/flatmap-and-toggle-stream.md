# `.flatmap` and `.toggle` work on a list without end

`(1..*).flatmap({ $_, $_ }).head(3)` gave an empty list; it is `(1 1 2)` now.
`.toggle` on an endless `.map` or a lazy array gives its elements as well.

`Z`, `X`, `zip`, `cross`, `roundrobin`, `flat` and `unique` no longer run a
`.map` or `.grep` to its end before their result is read:
`(@a.map({ say $_; $_ }) Z 1..3).head(1)` prints one line.
