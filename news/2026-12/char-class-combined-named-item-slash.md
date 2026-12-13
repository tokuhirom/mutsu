# A `/` in a later combined-class group no longer ends the regex

`/<+[x] -digit +[/]>/` did not compile: the scanner that finds the end of a
slash-delimited regex skips character classes group by group, but after a
named item such as `-digit` or `-punct` it stopped following the class, so
the `/` in `+[/]` was taken as the closing delimiter (#21731). `m{...}`
worked because its delimiter is not `/`.

The scanner now steps over a named item (`digit`, `:Nd`, `:Block(...)`)
between groups and keeps reading the class. TXN::Parser's `asset-symbol`
token, `<+[\D] -[+] -[\s] -punct +[./]>+`, now compiles.
