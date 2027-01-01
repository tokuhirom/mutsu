# The List of a Seq refuses an element store

`my $r := (1..3).map({ @a[0, 1] }).List; $r[1] = 72` wrote `72` into `@a`. Only
the elements of the `Seq` itself are stored into that way. The List that
`.List`, `.list` or `.cache` answers now refuses the store, as in Rakudo.
