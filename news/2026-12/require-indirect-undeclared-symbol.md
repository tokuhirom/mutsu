# `require ::($n)` of a file that does not declare `$n`

A computed `require ::($n)` whose file loads but declares no `$n` now behaves
as Rakudo's does. Using its value throws `No such symbol`, so
`(try require ::($n)) === Nil` is true, and no `$n` package is left behind.
A plain `require ::($n);` statement stays quiet. Before, mutsu handed back a
stub package, which sent DB::Xoos's role probe into endless recursion (#22572).
