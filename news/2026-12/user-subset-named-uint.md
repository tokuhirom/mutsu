# A user `subset UInt` decides by its own `where`

`subset UInt of Int where * > 5` was ignored: smartmatch, parameter binding and
multi dispatch kept answering with core `UInt` (`* >= 0`), so `3 ~~ UInt` was
`True`. The core `UInt` arm of the type matcher and the multi-dispatch
program's native `>= 0` check now step aside when the running unit declares a
subset of that name, as the other core-named subsets already did (#21450).
