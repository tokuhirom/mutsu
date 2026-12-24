# Writes to the elements of a Buf, and what a Buf takes

The list methods of a `Buf` hand out its elements as containers:
`.value++ for $buf.pairs`,
`$buf.map({ $_++ })`, `$buf>>++` and `$buf.list[0] = 9` now write the Buf. A
list kept in a variable (`my $l = $buf.list`) still holds the values. `$buf.ASSIGN-POS`, and `:kv`, `:p`, `:k` and `:v`
on a slice of a Buf, work.

A `Buf` or `Blob` refuses a value that is no integer (`buf8.new("a")`,
`$buf.push(1.5)`), where the element became 0 before. Binding one of its
elements dies with `X::Bind` in place of replacing the Buf by an Array, and a
store into a `Blob` names the element it could not modify.

The list methods of an Array held in a variable, an element or an accessor hand
out its element containers too: `$_++ for $aref.reverse` and `my $l =
$aref.skip(1); $l[0] = 9` write the Array. `$seq[0]++` on a stored `Seq` is no
longer lost.

`floor` and `ceiling` of a `Num` answer an exact `Int` when called through
`&floor` too (`@a.map(&floor)`).
