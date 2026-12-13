# `push @k.tail.types, $x` pushes into the attribute

`push`, `unshift`, `append` and `prepend` on an attribute accessor called on
a method call's result (`push @keys.tail.types, $tag`, `unshift @k.first.items, 0`)
now push into the attribute, instead of dying with `No such method` for the
object's own type. Intl::BCP47 builds its extension keys this way.
