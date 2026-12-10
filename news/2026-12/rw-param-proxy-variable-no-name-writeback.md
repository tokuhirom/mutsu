# An rw parameter bound to a Proxy variable writes nothing back by name

ADR-19693 stage 4: an `is rw`, `is raw` or sigilless parameter given a
variable that holds a `Proxy` (`my $p := Proxy.new(...)`) already bound the
`Proxy` itself, so every write fired its `STORE` as it happened. The binder
still queued a by-name exit writeback of the parameter into the caller's
variable (`rw_bindings` `("x", "p")`). That write only re-stored the binding
the variable already had.

The binder now drops that writeback when it binds the `Proxy`: the `Proxy`
is the caller's container, as ADR-19693 D1 states. A new test pins rakudo's
behaviour: one `STORE` per write, the write visible during the call and after
a `die`, and the caller's variable still bound to the `Proxy`.
