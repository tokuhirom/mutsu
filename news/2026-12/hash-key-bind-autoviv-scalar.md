# Binding a key of an undefined scalar aliases the source

`my $d; $d<k> := $e` autovivified the Hash with a copy of `$e`'s value, so a
later `$e = 7` did not show through `$d<k>` (and a write to `$d<k>` did not
reach `$e`). The autoviv branch of the element store now installs the bound
cell, exactly as the store into an existing Hash does (#20500).
