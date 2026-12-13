# A `given` over a bound non-Scalar keeps its flattening topic

`my $y := 1..3; given $y { my @a = $_ }` gave `@a` one element: `given`
aliases the topic to `$y`'s binding, but mutsu either kept a plain value topic
(a read-only binding) or boxed the source into a shared Scalar cell, so
`ItemizeVar` saw a Scalar and itemized `$_`.

When the source's binding is the bound-decont holder a `:=` of a non-Scalar
seats (ADR-0097 §19), the topic now takes that binding, read as `ItemizeVar`
reads it, so `my @a = $_` flattens as `my @a = $y` does; the holder keeps the
binding's read-only refusal (#21428).
