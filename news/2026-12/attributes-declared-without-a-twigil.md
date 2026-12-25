# `has $a` declares `$!a`, and `$a` is the same attribute

In a class with `has $a`, a write to `$a` in a method, a closure, a nested
routine or an attribute's default now reaches the attribute, and a parameter or a
`my $a` hides it as it hides any variable (#23900).
