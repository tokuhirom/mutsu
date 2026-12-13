# A multi-parameter `for` loop's variable as a named argument

`for %h.kv -> $name, $value { C.new(:value($name)) }` built `C` with `Any`
whenever a later loop or a later `my` in the same scope declared another
`$name`. The loop binds its parameters to hidden slots, but the named
argument's container tag named the declared spelling, so the callee looked
the name up and found the later variable's unset slot. The tag and the
argument source now name the slot the loop actually uses. This was behind
most of the Alma distribution's failing tests ("Variable 'x' is not
declared" from its own runtime).
