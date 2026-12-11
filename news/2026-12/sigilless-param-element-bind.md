# Binding an element to a sigilless parameter binds the caller's container

`%h{$k} := v` and `@a[$i] := v`, where `v` is a sigilless parameter
(`Mu \v`) bound to the caller's `$c`, now bind `$c`'s container, as in rakudo.
A later `$c = 2` shows through the element, and a write through the element
reaches `$c`. Before, a sub stored the plain value, while a method already
bound the container. The element bind now captures the term's container the
way `key => v` does. A parameter bound to a plain value stays read-only
through the element. This is the bind ArrayHash's `BIND-KEY($key, Mu \value)`
makes. Its `13-bind-key` subtest still needs #21072, an outer variable bound
from a closure (#21067).
