# `cas` on an attribute's element writes the attribute

`cas @!buckets[$i], -> $v { $v + 1 }` inside a method left the attribute
unchanged. The element form of `cas` went through an atomic store keyed by a
lexical variable name, which an attribute does not have. An attribute array
or hash element is now written through the ordinary element assignment, so
the swap lands. A lexical `@a[$i]` keeps the atomic path.

Prometheus::Client counts its histogram buckets this way; its buckets now
fill in (#21646).
