# `$obj.attr{$k} = $v` reads a plain accessor directly

A subscript store through a method (`$res.children{$key} = $node`) first calls
the method to get the container. It is then the element store's target. For a
generated public accessor, that call took the general method-call path:
about 16,000 instructions per store, just to read the attribute back. The
store now asks the same memoized gate the VM's fast accessor read uses. When
the accessor is the plain generated one (not overridden, wrapped, deprecated
or on a CStruct), it reads the attribute straight from the instance.

The element type check for a typed `%`/`@` attribute also found the
attribute's sigil by cloning every attribute definition in the MRO. It now
looks the public attribute up without copying.

`ML::TriesWithFrequencies`' `merge` stores each merged child this way
(#21074).
