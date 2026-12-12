# A subscript store through a copy-returning accessor is dropped, not refused

`class Copy { has %.h; method h { %!h.clone } }; $c.h<lost> = 1` died with
`X::Assignment::RO: method 'h' is not rw`. Rakudo stores into the container
the method returned and drops it with that container, so the attribute is
unchanged and nothing dies. mutsu now does the same: when the accessor is a
user method that is not rw and does not hand back an attribute container,
the element store skips the setter write-back. A method that returns the
attribute's own Hash or Array still stores into it. (#21257)
