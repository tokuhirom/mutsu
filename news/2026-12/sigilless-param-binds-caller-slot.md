# A sigilless parameter binds the caller's variable through the call-frame record too

ADR-19693 stage 3b (#19693). Stage 3a made the general binder bind a `$` `is rw`
/ `is raw` parameter to the caller's own slot, promoted to a cell through the
call-frame record, with no by-name writeback. A sigilless `\x` parameter now
takes the same route when its argument is a `$` variable of the calling
routine. `x = 5` writes the caller's variable, `x.VAR.name` is that variable's
name, and a relay to another sigilless or `is rw` parameter writes the same
container. A sigilless parameter bound to a value stays readonly.

The topic, dynamic variables and sigilless terms (`my \t = ...`) as arguments
still take the by-name route. So do the method and closure binders, which
reach the general binder only for some signatures.
