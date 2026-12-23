# A chained store reaches the element of a Seq

- `my $s = @a.map({ [$_, 0] }); $s[0][1] = 5` changes the array the Seq holds. The store was dropped without an error. (#23418)
