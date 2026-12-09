# An assignment through an rw Proxy method evaluates to the Proxy

`$obj.p = $v`, where `p` is an `is rw` method that answers a `Proxy`, used to
evaluate to `$v`. rakudo evaluates it to the Proxy container, so reading the
assignment's value FETCHes. mutsu now does the same, and a sunk assignment
still never FETCHes. HTTP::Headers relies on this: its
`method ASSIGN-KEY(... --> HTTP::Header) { self.header($key) = $value }` passes
its return type check only when the value is the header object FETCHed from
the Proxy. `t/hash-like.t` now passes (#20775).
