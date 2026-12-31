# `temp` behind a Proxy is undone, and a Pair no longer writes into a List

`temp` and `let` on an element of what a `Proxy` holds (`temp $p<a> = 4`), and
on an element that is bound to a `Proxy`, kept the new value after the block.
They are undone now (#25898).

A Pair whose value is an element of a List gave that element a container:

```raku
my $s = (1, 2);
my $q = k => $s[0];
$q.value = 9;    # changed $s; now "Cannot modify an immutable Int"
```

The value of such a Pair is the element itself. The same goes for a loop over a
slice of a List (`for @list[0, 1] { $_ = 9 }`).

An element that `temp` created and the block deleted stays deleted, and a refused
`temp $list[5] = 4` no longer lengthens the List.
