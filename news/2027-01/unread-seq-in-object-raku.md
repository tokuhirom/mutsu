# `.raku` of an object shows the Seqs in its attributes

`$o.list.push(@a.map(* + 1)); say $o` shows `(2, 3, 4).Seq` in the attribute,
where it showed `().Seq` until something read the Seq.
