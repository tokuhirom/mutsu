# `$_.key` / `$_.value` run first at their call site

A `.key` or `.value` on a Pair held in a variable -- JSON::Fast's encoder makes
two per hash entry it writes, through `for pairs { ... .key.Str ...
jsonify(.value) }` -- compiles to a `CallMethodMut` site, and the Pair
accessor lane that answers it from the built-in `Pair` row sat behind the
site's other layers: the scalar-row memo, the out-of-band and lazy named
argument layers, the site cache, the constructor front and the method-site
lane. Each asked its own question about the receiver before declining, and
the lane itself cloned the Pair and re-ran the full `augment` probe on every
call.

The lane now runs first. None of the layers in front of it answered such a
call differently: they need arguments, an instance receiver, `.new` or
`.VAR`, or answer from the same row. It checks the method name before it reads
any state, so every other call leaves at once; reads the Pair where it sits on
the stack instead of a clone; and remembers per registry method generation
that no `augment` takes `.key`/`.value` from the built-in row, so the probe
runs once per generation instead of once per call.
