# `PRE` runs ahead of `INIT`

A unit's `PRE` phasers now run before its `INIT` and `ENTER` phasers and its
mainline, also in an `EVAL` and wherever in the unit they are written (#23988).
