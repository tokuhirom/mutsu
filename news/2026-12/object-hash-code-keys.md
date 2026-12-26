# A code object is a key of an object hash

`my %h{Any}; %h{$block} = 1` called the block and filed the value under what it
returned; a read, `:exists`, `:delete`, `:k`/`:v`/`:p`/`:kv`, a slice and a
QuantHash did the same. The code object is the key now, as in Rakudo, and an
object with its own `AT-KEY` or `EXISTS-KEY` receives it. `[...]` still calls a
code object with the element count (`@a[*-1]`), and a hash with string keys
still coerces it to a string (#24405).
