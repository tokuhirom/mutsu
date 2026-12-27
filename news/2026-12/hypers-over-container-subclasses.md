# Hyper operators over a class that is an Array or a Hash

`class P is Array { }; P.new(1, 2)>>.succ`, `$p »+« $p`, `-«$p` and `$p>>++`
walk what the object stores and answer a `P`; the object used to count as one
item. Objects with their own `iterator` or `list` are walked too.

A subscript that a class does not support is refused instead of ignored:
`$o<a>:delete` without `DELETE-KEY`, `$o<a> := 1` without `BIND-KEY`, and
`$o<z><b> = 1` where `AT-KEY` hands out a plain value.
