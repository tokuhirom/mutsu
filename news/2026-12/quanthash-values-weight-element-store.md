# QuantHash `.values` weight cells take element stores

A mutable QuantHash's `.values` weight cells, once held in a List
(`my @c := $bag.values.List`), now write an element assignment
(`@c[0] = 5`), an element increment or decrement (`@c[0]++`) and a topic
increment in `.map({ $_++ })` through to the QuantHash's weight, and a zero
weight removes the key, as in rakudo. The weight store now happens in the
shared cell-store check (`coerce_container_cell_store`), so every assignment
path that respects a cell's own metadata routes it, instead of only the
scalar-assignment and for-loop paths. (#20890)
