# A slipped pair keeps its key outside argument lists

`[|(42 => 1)]`, `my @a = |$pair, 2`, `|$pair xx 2`, a block that ends in
`|$pair` and every other `|` that is not an argument now yield the pair with
the key it has. The key used to become its string, `"42" => 1`, as it does when
a pair is slipped into an argument list and names an argument (#23588). An
object hash slipped into a list keeps its keys the same way.
