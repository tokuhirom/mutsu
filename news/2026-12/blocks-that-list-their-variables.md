# Blocks that answer a list of their variables are faster, and readonly elements stay readonly

A block such as `{ ($_, $k) }`, `{ |($_, .chars) }` or `-> $x { ($x, $k) }`
makes a list that shares the containers of its variables. It used to look each
of them up by name, in a full call frame. The containers are now handed over
directly.

A list also holds only the value of a readonly parameter now, in every kind of
block: `(-> $x { ($x, 2) })(1)[0] = 5` dies, as in Rakudo, instead of changing
the list.
