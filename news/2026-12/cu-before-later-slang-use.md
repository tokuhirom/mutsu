# `$*CU` read during an export is the unit parsed so far, also before a later slang `use`

A module's `sub EXPORT` can read the importing unit's `$*CU`, for example to push a CHECK
phaser that rewrites the unit, as Qwiratry's `Aggregate::Driver` does. mutsu builds that `$*CU`
by parsing the unit's text again and replaying what its slangs did (#20103). When a slang `use`
came after the exporting module, the replay had no record of it yet. The build then failed, so
`$*CU` was undefined and the phaser was never installed. Qwiratry's `aggregate-aggsub` test died
with "aggreduce/aggmap body was not rewritten".

Now the re-parse stops at a slang `use` the unit's own parse has not reached yet, and `$*CU` is
the unit up to that statement. That matches rakudo, whose `$*CU` at that point holds what has
been parsed so far. The unit's check code builds `$*CU` again from the whole text (#20118).
