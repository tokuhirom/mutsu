# `($r, $r[0]) = 5, 6` writes the element of the Array `$r` held

The first target was written before the second was found, so the `6` went into
the `5` and overwrote it, or the assignment died. The Array that `$r` held gets
the `6`, as in Rakudo.
