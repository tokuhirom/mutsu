# List assignments keep containers apart, and bound entries bound

`(f(0), f(1)) = %t<z>, 5` stored the missing entry itself, so a later write to
the target created `%t<z>`. `%h<a b> = 1, [2]` replaced the container that a name
was bound to with `:=`. `($s, $n) = 1, Int` with `my int $n` stored the type
object instead of dying.
