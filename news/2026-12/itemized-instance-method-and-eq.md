# Methods and `eq` see an itemized object, not its container

An object held in a `$` container (`$(...)`, `.item`, or an attribute stored
through `Attribute.set_value` with `(my $ = $value)`) is a `Scalar`-wrapped value
in mutsu. String comparison and the `.raku`/`.gist` method dispatch did not look
through that wrapper: `$(Buf.new(1)) eq Buf.new(1)` died trying to stringify a
Buf, and `F.new.item.raku` ignored the class's own `raku` method. Now the
`eq`-family operators compare the contained values, and a method call's receiver
is the object itself (`.VAR` still sees the container). Binary::Structured's
`t/041-array-bytes.t` now passes (#20924).
