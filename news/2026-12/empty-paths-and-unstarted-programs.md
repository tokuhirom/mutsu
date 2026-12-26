# Empty paths, `rmdir`, and programs that do not start

`"".IO`, `slurp ""`, `copy "", $to` and the other file routines refuse an empty
string, which they took for the current directory. `rmdir` answers the list of
the paths it removed. A `Proc` whose program did not start has Rakudo's signal,
`Nil` for a pid, and its error text. `"a" mod 2`, `"a" div 2` and `"a" =~= "b"`
fail; they gave `0` and `True`.
